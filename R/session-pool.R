# --- Session pool --------------------------------------------------------------
# With session = "fork" or "reuse", the in-process strategies do not start a new R
# for each mutant. Each worker has a session that has loaded the test framework and
# the dependencies of the package, and runs one mutant at a time:
#
# - "fork": a mutant runs in a fork of the session, which exits with everything the
#   mutant changed. The session itself never runs the tests.
#   Forks share its temporary directory, which is emptied in between.
# - "reuse": a mutant runs in the session itself, which restore_session() then
#   cleans up. See reused-sessions.R for how its verdicts are checked.
#
# If `swap` is TRUE, the session also keeps the unmutated package loaded, see
# function-swap.R.

fork_supported <- function() .Platform$OS.type == "unix"

# The sessions are environments: `r`, the callr session; `ready`, whether it has
# loaded the dependencies; `passes`, how often it passed the unmutated test suite;
# `mutants`, how many it ran; `killed` and `filters`, see reused-sessions.R.
new_session_pool <- function(mode, pkg_dir, packages, swap = TRUE) {
  pool <- new.env(parent = emptyenv())
  pool$mode <- mode
  pool$pkg_dir <- pkg_dir
  pool$packages <- packages
  pool$swap <- swap
  pool$idle <- list()
  pool$closed <- FALSE
  # With session = "auto", changing the mode is not worth a warning.
  pool$auto <- FALSE
  # Seconds to start a session, load the dependencies and clean up, per session.
  pool$timings <- list()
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
  text <- paste(reason, "Starting a new R session for each mutant instead.")
  if (pool$auto) message(text) else warning(text, call. = FALSE)
  close_session_pool(pool)
}

start_session <- function() {
  session <- new.env(parent = emptyenv())
  started <- as.numeric(Sys.time())
  # The environment of callr::r(): among others, tests must not open a browser.
  session$r <- callr::r_session$new(
    callr::r_session_options(env = c(callr::rcmd_safe_env(), R_TESTS = "")),
    wait = TRUE
  )
  session$start_seconds <- as.numeric(Sys.time()) - started
  session$ready <- FALSE
  session$passes <- 0L
  session$mutants <- 0L
  session$killed <- character()
  session$filters <- character()
  session
}

# Runs in the session, before its first mutant. callr's own environment keeps the
# initial state: tests do not see it among the global variables.
prepare_session <- function(pkg_dir, packages, helpers, load_base, not_cran) {
  # nocov start
  started <- as.numeric(Sys.time())
  imports <- lapply(c("Depends", "Imports"), function(field) {
    deps <- pkgload::pkg_desc(pkg_dir)$get_field(field, default = "")
    pkgload::parse_deps(deps)$name
  })
  for (package in c(packages, unlist(imports))) {
    # If one cannot be loaded, load_all() reports it for each mutant.
    try(loadNamespace(package), silent = TRUE)
  }
  h <- list2env(helpers, parent = globalenv())
  h$load_seconds <- as.numeric(Sys.time()) - started
  h$pkg_dir <- pkg_dir
  h$package <- pkgload::pkg_name(pkg_dir)
  assign("mutator", h, envir = as.environment("tools:callr"))
  if (h$reuse) {
    h$state <- h$session_state()
  } else if (load_base) {
    h$load_base_package(h, not_cran)
  }
  NULL
  # nocov end
}

# Runs in the session.
run_in_fork <- function(body, args, out_file, swap = NULL, prepare = NULL) {
  # nocov start
  if (!is.null(prepare)) {
    do.call(prepare$run, prepare$args)
  }
  temp_files <- function() {
    list.files(tempdir(), all.files = TRUE, full.names = TRUE, no.. = TRUE)
  }
  before <- temp_files()
  h <- get("mutator", envir = as.environment("tools:callr"))
  # parallel does not have these functions on Windows, which R CMD check reports.
  fork <- getExportedValue("parallel", "mcparallel")
  collect <- getExportedValue("parallel", "mccollect")
  child <- fork({
    out <- processx::conn_create_file(out_file, write = TRUE)
    processx::conn_set_stdout(out, drop = FALSE)
    processx::conn_set_stderr(out)
    if (!is.null(swap)) {
      args$preloaded <- tryCatch(
        h$use_base_package(h, swap, args$not_cran), error = function(e) FALSE
      )
    }
    result <- tryCatch(
      list(value = do.call(body, args)),
      error = function(e) list(error = conditionMessage(e))
    )
    result$on_base <- isTRUE(args$preloaded)
    # A fork exits without running finalizers, which stop leftover processes.
    gc()
    result
  })
  result <- collect(child)[[1L]]
  unlink(setdiff(temp_files(), before), recursive = TRUE, force = TRUE)
  if (is.null(result) || inherits(result, "try-error")) {
    result <- list(error = "the test process crashed", unusable = TRUE)
  }
  # When R crashes, it deletes its temporary directory, here also that of the session.
  if (!dir.exists(tempdir())) {
    result$unusable <- TRUE
  }
  result
  # nocov end
}

# Runs in the session.
run_in_session <- function(body, args, out_file, swap = NULL, prepare = NULL) {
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
  h <- get("mutator", envir = as.environment("tools:callr"))
  on_base <- tryCatch(
    h$use_base_package(h, swap, args$not_cran), error = function(e) FALSE
  )
  if (on_base) {
    args$preloaded <- TRUE
  }
  result <- tryCatch(
    list(value = do.call(body, args)),
    error = function(e) list(error = conditionMessage(e))
  )
  # Set by the test runners. The cleanup removes it.
  result$failed_file <- getOption("mutator.failed_file")
  result$on_base <- on_base
  result$no_base <- h$no_base
  started <- as.numeric(Sys.time())
  h$restore_base_package(h, on_base)
  result$load_seconds <- h$load_seconds
  result$clean_seconds <- as.numeric(Sys.time()) - started
  result
  # nocov end
}

# Run `body(args)` in a session of the pool. Returns an object with the methods of
# a callr process that jobs use, so a job does not need to know how its process
# started. With a `swap`, `body` gets `preloaded = TRUE` if the package is loaded.
start_session_process <- function(pool, body, args, out_file, swap = NULL) {
  if (length(pool$idle) > 0L) {
    session <- pool$idle[[1L]]
    pool$idle <- pool$idle[-1L]
  } else {
    session <- start_session()
  }
  in_session <- function(f) `environment<-`(f, globalenv())
  reuse <- identical(pool$mode, "reuse")
  prepare <- if (!session$ready) {
    helpers <- lapply(list(
      session_state = session_state, restore_session = restore_session,
      load_base_package = load_base_package, has_mutable_state = has_mutable_state,
      use_base_package = use_base_package, restore_base_package = restore_base_package,
      replace_binding = replace_binding, replace_s4_method = replace_s4_method,
      eval_without = eval_without
    ), in_session)
    list(run = in_session(prepare_session), args = list(
      pool$pkg_dir, pool$packages, c(helpers, reuse = reuse),
      load_base = pool$swap && !is.null(args$not_cran), not_cran = args$not_cran
    ))
  }
  session$r$call(
    in_session(if (reuse) run_in_session else run_in_fork),
    list(
      body = in_session(body), args = args, out_file = out_file,
      swap = if (pool$swap) swap, prepare = prepare
    )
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
        if (!is.null(result$clean_seconds)) {
          pool$timings <- c(pool$timings, list(c(
            start = session$start_seconds, load = result$load_seconds,
            clean = result$clean_seconds
          )))
        }
        if (isTRUE(result$no_base)) {
          pool$swap <- FALSE
        }
        if (pool$closed || isTRUE(result$unusable)) {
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
    # Whether it ran on the package that the session keeps loaded.
    on_base = function() isTRUE(result$on_base),
    # The session is running the mutant, or waiting for its fork: it cannot be kept.
    kill_tree = function() session$r$kill_tree(),
    poll_target = function() session$r$get_poll_connection()
  )
}

# The whole suite of the unmutated package, recording that its session passed it.
# `on_base`: use the package that the session keeps loaded, if it does.
start_unmutated_tests <- function(context, pkg_path, timeout_seconds = NA_real_,
                                  on_base = FALSE) {
  context["swap"] <- list(if (on_base) list())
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
session_pool_works <- function(context, pkg_dir, timeout_seconds, on_base = FALSE) {
  final <- tryCatch(
    run_job_sync(start_unmutated_tests(context, pkg_dir, timeout_seconds, on_base)),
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
resolve_session_pool <- function(session, framework, pkg_dir, isolate = FALSE) {
  if (identical(session, "new")) {
    return(NULL)
  }
  auto <- identical(session, "auto")
  if (auto) {
    if (is.null(framework$session_packages)) {
      return(NULL)
    }
    session <- if (fork_supported()) "fork" else "reuse"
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
  # Loaded from `pkg_dir`, the package would give all mutants the same system.file().
  pool <- new_session_pool(session, pkg_dir, framework$session_packages, swap = !isolate)
  pool$auto <- auto
  pool
}

# In a few packages, checking the kills of a session took about a fifth of the test
# time of its mutants.
canary_share <- 0.2

# Whether session = "reuse" is expected to save time. Each mutant saves the time to
# start R and load the dependencies, but the unmutated suite has to pass twice in a
# session, and canary runs repeat some tests.
reuse_saves_time <- function(pool, mutant_ids, test_plan, suite_seconds) {
  if (length(pool$timings) == 0L) {
    # No calibration: measure a run that does nothing.
    process <- start_session_process(pool, function() NULL, list(), tempfile())
    while (process$is_alive()) Sys.sleep(0.05)
  }
  if (length(pool$timings) == 0L) {
    return(FALSE)
  }
  saved <- stats::median(vapply(pool$timings, function(t) {
    t[["start"]] + t[["load"]] - t[["clean"]]
  }, numeric(1)))
  test_seconds <- unlist(lapply(mutant_ids, function(id) {
    plan <- test_plan[[id]]
    if (identical(plan$action, "survived")) {
      return(NULL)
    }
    min(plan$cost, suite_seconds, na.rm = TRUE)
  }))
  passes <- max(0L, vapply(pool$idle, function(session) session$passes, integer(1)))
  checks <- max(0, 2 - passes) * suite_seconds + canary_share * sum(test_seconds)
  length(test_seconds) * saved > checks
}

# For session = "auto", after calibration: close the pool if it would not save time.
choose_session <- function(pool, mutant_ids, test_plan, suite_seconds) {
  if (identical(pool$mode, "reuse") &&
    !reuse_saves_time(pool, mutant_ids, test_plan, suite_seconds)) {
    close_session_pool(pool)
    message(
      "Starting a new R session for each mutant: reusing sessions would not save time."
    )
  }
}
