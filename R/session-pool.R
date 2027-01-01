# --- Session pool --------------------------------------------------------------
# With session = "fork" or "reuse", the in-process strategies do not start a new R
# for each mutant. Each worker has a session that has loaded the test framework and
# the dependencies of the package, and runs one mutant at a time:
#
# - "fork": a mutant runs in a fork of the session, which exits with everything the
#   mutant changed. The session itself never loads the package nor runs its tests.
#   Forks share its temporary directory, which is emptied in between.
# - "reuse": a mutant runs in the session itself, which restore_session() then
#   cleans up. See reused-sessions.R for how its verdicts are checked.

fork_supported <- function() .Platform$OS.type == "unix"

# The sessions are environments: `r`, the callr session; `ready`, whether it has
# loaded the dependencies; `passes`, how often it passed the unmutated test suite;
# `mutants`, how many it ran; `killed` and `filters`, see reused-sessions.R.
new_session_pool <- function(mode, pkg_dir, packages) {
  pool <- new.env(parent = emptyenv())
  pool$mode <- mode
  pool$pkg_dir <- pkg_dir
  pool$packages <- packages
  pool$idle <- list()
  pool$closed <- FALSE
  # Mutants to run again in a new R, and how many canary runs failed.
  pool$doubtful <- character()
  pool$failed_canaries <- 0L
  pool
}

pool_active <- function(pool) !is.null(pool) && !pool$closed

# Jobs still running in a session of the pool finish normally.
close_session_pool <- function(pool) {
  pool$closed <- TRUE
  for (session in pool$idle) {
    doubt_mutants(pool, session$killed)
    session$r$kill_tree()
  }
  pool$idle <- list()
  invisible(NULL)
}

abandon_session_pool <- function(pool, reason) {
  warning(reason, " Starting a new R session for each mutant instead.", call. = FALSE)
  close_session_pool(pool)
}

start_session <- function() {
  session <- new.env(parent = emptyenv())
  # The environment of callr::r(): among others, tests must not open a browser.
  session$r <- callr::r_session$new(
    callr::r_session_options(env = c(callr::rcmd_safe_env(), R_TESTS = "")),
    wait = TRUE
  )
  session$ready <- FALSE
  session$passes <- 0L
  session$mutants <- 0L
  session$killed <- character()
  session$filters <- character()
  session
}

# Runs in the session, before its first mutant. callr's own environment keeps the
# initial state: tests do not see it among the global variables.
prepare_session <- function(pkg_dir, packages, helpers) {
  # nocov start
  imports <- lapply(c("Depends", "Imports"), function(field) {
    deps <- pkgload::pkg_desc(pkg_dir)$get_field(field, default = "")
    pkgload::parse_deps(deps)$name
  })
  for (package in c(packages, unlist(imports))) {
    # If one cannot be loaded, load_all() reports it for each mutant.
    try(loadNamespace(package), silent = TRUE)
  }
  if (!is.null(helpers)) {
    helpers$package <- pkgload::pkg_name(pkg_dir)
    helpers$state <- helpers$session_state()
    assign("mutator", helpers, envir = as.environment("tools:callr"))
  }
  NULL
  # nocov end
}

# Runs in the session.
run_in_fork <- function(body, args, out_file, prepare = NULL) {
  # nocov start
  if (!is.null(prepare)) {
    do.call(prepare$run, prepare$args)
  }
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

# Runs in the session.
run_in_session <- function(body, args, out_file, prepare = NULL) {
  # nocov start
  if (!is.null(prepare)) {
    do.call(prepare$run, prepare$args)
  }
  out <- processx::conn_create_file(out_file, write = TRUE)
  old_out <- processx::conn_set_stdout(out, drop = FALSE)
  old_err <- processx::conn_set_stderr(out, drop = FALSE)
  on.exit({
    processx::conn_set_stdout(old_out)
    processx::conn_set_stderr(old_err)
    close(out)
  })
  result <- tryCatch(
    list(value = do.call(body, args)),
    error = function(e) list(error = conditionMessage(e))
  )
  # Set by the test runners. The cleanup removes it.
  result$failed_file <- getOption("mutator.failed_file")
  helpers <- get("mutator", envir = as.environment("tools:callr"))
  helpers$restore_session(helpers$state, helpers$package)
  result
  # nocov end
}

# Run `body(args)` in a session of the pool. Returns an object with the methods of
# a callr process that jobs use, so a job does not need to know how its process
# started.
start_session_process <- function(pool, body, args, out_file) {
  if (length(pool$idle) > 0L) {
    session <- pool$idle[[1L]]
    pool$idle <- pool$idle[-1L]
  } else {
    session <- start_session()
  }
  in_session <- function(f) `environment<-`(f, globalenv())
  reuse <- identical(pool$mode, "reuse")
  prepare <- if (!session$ready) {
    helpers <- if (reuse) {
      list(
        session_state = in_session(session_state),
        restore_session = in_session(restore_session)
      )
    }
    list(run = in_session(prepare_session), args = list(pool$pkg_dir, pool$packages, helpers))
  }
  session$r$call(
    in_session(if (reuse) run_in_session else run_in_fork),
    list(body = in_session(body), args = args, out_file = out_file, prepare = prepare)
  )
  session$ready <- TRUE

  result <- NULL
  list(
    session = session,
    is_alive = function() {
      if (!is.null(result)) {
        return(FALSE)
      }
      message <- session$r$read()
      if (!is.null(message) && identical(as.integer(message$code), 200L)) {
        result <<- if (is.null(message$error)) {
          message$result
        } else {
          list(error = conditionMessage(message$error))
        }
        if (pool$closed) {
          session$r$kill_tree()
        } else {
          pool$idle <- c(pool$idle, list(session))
        }
      } else if (!session$r$is_alive()) {
        result <<- list(error = "the R session running the tests crashed")
      }
      is.null(result)
    },
    get_result = function() {
      if (!is.null(result$error)) {
        stop(result$error, call. = FALSE)
      }
      result$value
    },
    failed_file = function() result$failed_file,
    # The session is running the mutant, or waiting for its fork: it cannot be kept.
    kill_tree = function() session$r$kill_tree(),
    poll_target = function() session$r$get_poll_connection()
  )
}

# The whole suite of the unmutated package, recording that its session passed it.
start_unmutated_tests <- function(context, pkg_path, timeout_seconds = NA_real_) {
  job <- start_package_tests(context, pkg_path, timeout_seconds)
  if (is_job(job) && is.list(job$proc)) {
    finish <- job$on_exit
    job$on_exit <- function(job) {
      result <- finish(job)
      session <- job$proc$session
      session$passes <- session$passes + isTRUE(result$passed)
      result
    }
  }
  job
}

# Whether the tests of the unmutated package pass in a session of the pool: threads
# or external resources opened by a dependency may not survive a fork.
session_pool_works <- function(context, pkg_dir, timeout_seconds) {
  final <- tryCatch(
    run_job_sync(start_unmutated_tests(context, pkg_dir, timeout_seconds)),
    error = function(e) NULL
  )
  is.list(final) && isTRUE(final$passed)
}

unmutated_failure <- function(pool) {
  sprintf(
    "The tests of the unmutated package fail in a %s R session.",
    if (identical(pool$mode, "fork")) "forked" else "reused"
  )
}

# The pool to run the mutants with, or NULL to start a new R for each of them.
resolve_session_pool <- function(session, framework, pkg_dir) {
  if (identical(session, "new")) {
    return(NULL)
  }
  reason <- if (identical(session, "fork") && !fork_supported()) {
    "R cannot fork on this platform"
  } else if (is.null(framework$session_packages)) {
    sprintf("the '%s' strategy runs the tests in an installed package", framework$id)
  }
  if (!is.null(reason)) {
    warning(sprintf(
      "session = \"%s\" is not available: %s. Starting a new R session for each mutant.",
      session, reason
    ), call. = FALSE)
    return(NULL)
  }
  new_session_pool(session, pkg_dir, framework$session_packages)
}
