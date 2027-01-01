# --- Fork server ---------------------------------------------------------------
# With session = "fork", the in-process strategies do not start a new R for each
# mutant. Each worker has a server, an R session that has loaded the test framework
# and the dependencies of the package, but never the package itself nor its tests.
# A mutant runs in a fork of it, which exits with everything the mutant changed.
#
# A fork shares the temporary directory of its server, hence one server per
# worker, running one mutant at a time and emptying that directory in between.

fork_supported <- function() .Platform$OS.type == "unix"

new_fork_pool <- function(pkg_dir, packages) {
  pool <- new.env(parent = emptyenv())
  pool$pkg_dir <- pkg_dir
  pool$packages <- packages
  pool$idle <- list()
  pool
}

close_fork_pool <- function(pool) {
  for (server in pool$idle) {
    server$kill_tree()
  }
  pool$idle <- list()
  invisible(NULL)
}

start_fork_server <- function(pool) {
  server <- callr::r_session$new(
    # The environment of callr::r(): among others, tests must not open a browser.
    callr::r_session_options(env = c(callr::rcmd_safe_env(), R_TESTS = "")),
    wait = TRUE
  )
  server$run(function(pkg_dir, packages) {
    # nocov start
    imports <- lapply(c("Depends", "Imports"), function(field) {
      deps <- pkgload::pkg_desc(pkg_dir)$get_field(field, default = "")
      pkgload::parse_deps(deps)$name
    })
    for (package in c(packages, unlist(imports))) {
      # If one cannot be loaded, load_all() reports it for each mutant.
      try(loadNamespace(package), silent = TRUE)
    }
    NULL
    # nocov end
  }, list(pkg_dir = pool$pkg_dir, packages = pool$packages))
  server
}

# Runs in the server.
run_in_fork <- function(body, args, out_file) {
  # nocov start
  temp_files <- function() {
    list.files(tempdir(), all.files = TRUE, full.names = TRUE, no.. = TRUE)
  }
  before <- temp_files()
  # parallel does not have these functions on Windows, which R CMD check reports.
  fork <- getExportedValue("parallel", "mcparallel")
  collect <- getExportedValue("parallel", "mccollect")
  child <- fork({
    out <- processx::conn_create_file(out_file, write = TRUE)
    processx::conn_set_stdout(out, drop = FALSE)
    processx::conn_set_stderr(out)
    result <- tryCatch(
      list(value = do.call(body, args)),
      error = function(e) list(error = conditionMessage(e))
    )
    # A fork exits without running finalizers, which stop leftover processes.
    gc()
    result
  })
  result <- collect(child)[[1L]]
  unlink(setdiff(temp_files(), before), recursive = TRUE, force = TRUE)
  if (is.null(result) || inherits(result, "try-error")) {
    list(error = "the test process crashed")
  } else {
    result
  }
  # nocov end
}

# Run `body(args)` in a fork. Returns an object with the methods of a callr
# process that jobs use, so a job does not need to know how its process started.
start_fork_process <- function(pool, body, args, out_file) {
  if (length(pool$idle) > 0L) {
    server <- pool$idle[[1L]]
    pool$idle <- pool$idle[-1L]
  } else {
    server <- start_fork_server(pool)
  }
  environment(body) <- globalenv()
  runner <- run_in_fork
  environment(runner) <- globalenv()
  server$call(runner, list(body = body, args = args, out_file = out_file))

  result <- NULL
  list(
    is_alive = function() {
      if (!is.null(result)) {
        return(FALSE)
      }
      message <- server$read()
      if (!is.null(message) && identical(as.integer(message$code), 200L)) {
        result <<- if (is.null(message$error)) {
          message$result
        } else {
          list(error = conditionMessage(message$error))
        }
        pool$idle <- c(pool$idle, list(server))
      } else if (!server$is_alive()) {
        result <<- list(error = "the fork server crashed")
      }
      is.null(result)
    },
    get_result = function() {
      if (!is.null(result$error)) {
        stop(result$error, call. = FALSE)
      }
      result$value
    },
    # The server waits for its fork, so it cannot be kept.
    kill_tree = function() server$kill_tree(),
    poll_target = function() server$get_poll_connection()
  )
}

# Whether the tests of the unmutated package pass in a fork: threads or external
# resources opened by a dependency may not survive one.
fork_session_works <- function(context, pkg_dir, timeout_seconds) {
  final <- tryCatch(
    run_job_sync(start_package_tests(context, pkg_dir, timeout_seconds)),
    error = function(e) NULL
  )
  is.list(final) && isTRUE(final$passed)
}

# The pool to run the mutants with, or NULL to start a new R for each of them.
resolve_fork_pool <- function(session, framework, pkg_dir) {
  if (!identical(session, "fork")) {
    return(NULL)
  }
  reason <- if (!fork_supported()) {
    "R cannot fork on this platform"
  } else if (is.null(framework$session_packages)) {
    sprintf("the '%s' strategy runs the tests in an installed package", framework$id)
  }
  if (!is.null(reason)) {
    warning(sprintf(
      "session = \"fork\" is not available: %s. Starting a new R session for each mutant.",
      reason
    ), call. = FALSE)
    return(NULL)
  }
  new_fork_pool(pkg_dir, framework$session_packages)
}
