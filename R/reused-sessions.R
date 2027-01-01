# --- Reused sessions -----------------------------------------------------------
# With session = "reuse", a mutant may leave changes in its session that the
# cleanup does not undo, and that make the tests of later mutants fail. Hence:
#
# - a session must pass the unmutated suite twice (see needs_second_pass());
# - before a session stops, a canary run checks that the unmutated package still
#   passes the test files that killed its mutants. If not, these mutants run again, each
#   in a new R. Survivors passed their tests, so they need no check.

session_max_mutants <- 20L
max_failed_canaries <- 2L

# Both functions run in the session, and only use base R and pkgload.
session_state <- function() {
  # nocov start
  categories <- c("LC_COLLATE", "LC_CTYPE", "LC_MONETARY", "LC_NUMERIC", "LC_TIME")
  s3_table <- function(ns) asNamespace(ns)[[".__S3MethodsTable__."]]
  namespaces <- loadedNamespaces()
  list(
    options = options(),
    env = Sys.getenv(),
    search = search(),
    namespaces = namespaces,
    globals = ls(globalenv(), all.names = TRUE),
    wd = getwd(),
    locale = vapply(categories, Sys.getlocale, ""),
    temp_files = list.files(tempdir(), all.files = TRUE, no.. = TRUE),
    connections = rownames(showConnections()),
    rng = RNGkind(),
    s3_methods = lapply(stats::setNames(nm = namespaces), function(ns) {
      if (is.environment(s3_table(ns))) ls(s3_table(ns), all.names = TRUE)
    })
  )
  # nocov end
}

restore_session <- function(state, package, unload = TRUE) {
  # nocov start
  quietly <- function(expr) {
    try(suppressWarnings(suppressMessages(expr)), silent = TRUE)
  }
  while (sink.number() > 0L) sink()
  quietly(grDevices::graphics.off())
  # The dependencies stay loaded: they are not mutated, and some cannot be reloaded.
  new_namespaces <- setdiff(loadedNamespaces(), c(state$namespaces, package))
  for (ns in c(if (unload) package, Filter(pkgload::is_dev_package, new_namespaces))) {
    quietly(pkgload::unload(ns))
  }
  for (name in setdiff(search(), state$search)) {
    quietly(detach(name, character.only = TRUE))
  }

  # Methods that the package or its tests registered in other packages.
  for (ns in loadedNamespaces()) {
    table <- asNamespace(ns)[[".__S3MethodsTable__."]]
    if (!is.environment(table)) next
    for (method in setdiff(ls(table, all.names = TRUE), state$s3_methods[[ns]])) {
      owner <- tryCatch(
        environmentName(topenv(environment(table[[method]]))),
        error = function(e) "unknown"
      )
      if (owner %in% c("", "R_GlobalEnv", package)) {
        quietly(rm(list = method, envir = table))
      }
    }
  }

  for (name in setdiff(names(options()), names(state$options))) {
    quietly(options(stats::setNames(list(NULL), name)))
  }
  for (name in names(state$options)) {
    if (!identical(getOption(name), state$options[[name]])) {
      quietly(options(state$options[name]))
    }
  }
  env <- Sys.getenv()
  Sys.unsetenv(setdiff(names(env), names(state$env)))
  changed <- names(state$env)[!mapply(identical, unname(as.list(state$env)),
    unname(as.list(env[names(state$env)])))]
  if (length(changed) > 0L) {
    do.call(Sys.setenv, as.list(state$env)[changed])
  }
  for (category in names(state$locale)) {
    quietly(Sys.setlocale(category, state$locale[[category]]))
  }
  # Before the globals: this creates .Random.seed.
  quietly(do.call(RNGkind, as.list(state$rng)))
  rm(list = setdiff(ls(globalenv(), all.names = TRUE), state$globals), envir = globalenv())
  setwd(state$wd)
  for (con in setdiff(rownames(showConnections()), state$connections)) {
    quietly(close(getConnection(as.integer(con))))
  }
  temp_dir <- tempdir(check = TRUE)
  temp_files <- list.files(temp_dir, all.files = TRUE, no.. = TRUE)
  unlink(file.path(temp_dir, setdiff(temp_files, state$temp_files)), recursive = TRUE, force = TRUE)
  # Finalizers stop leftover processes.
  gc()
  invisible(NULL)
  # nocov end
}

doubt_mutants <- function(pool, ids) {
  pool$doubtful <- union(pool$doubtful, ids)
}

# The filters selecting the test file that failed or, if it is unknown, all those
# the mutant may have run; NA for the whole suite.
canary_filters <- function(failed_file, plan, filter_from_tokens) {
  if (is.character(failed_file) && length(failed_file) == 1L) {
    return(filter_from_tokens(capture_token(basename(failed_file))))
  }
  filters <- c(plan$test_filter, plan$next_stage$test_filter)
  if (is.null(plan$test_filter)) NA_character_ else filters
}

# Make `session` the next one that start_session_process() uses.
select_session <- function(pool, session) {
  others <- Filter(function(other) !identical(other, session), pool$idle)
  pool$idle <- c(list(session), others)
}

stop_session <- function(pool, session) {
  pool$idle <- Filter(function(other) !identical(other, session), pool$idle)
  session$r$kill_tree()
}

# Baseline and calibration runs count, if they ran in the same session.
needs_second_pass <- function(pool) {
  length(pool$idle) > 0L &&
    !any(vapply(pool$idle, function(session) session$passes >= 2L, logical(1)))
}

# A job running the unmutated package in `session`: `done(passed)` gets its outcome.
# `copy_package(root)` makes a copy of the package for it, as for the mutants.
start_canary <- function(pool, session, context, copy_package, timeout_seconds,
                         test_filter, done) {
  root <- tempfile("mutator_canary_")
  # As most of its mutants.
  context["swap"] <- list(list())
  select_session(pool, session)
  job <- tryCatch(
    start_package_tests(context, copy_package(root), timeout_seconds, test_filter),
    error = function(e) job_result(FALSE, conditionMessage(e))
  )
  if (!is_job(job)) {
    unlink(root, recursive = TRUE, force = TRUE)
    done(FALSE)
    return(job)
  }
  finish <- job$on_exit
  clean <- job$cleanup
  job$on_exit <- function(job) {
    result <- finish(job)
    done(isTRUE(result$passed))
    result
  }
  job$on_timeout <- function(job) done(FALSE)
  job$cleanup <- function() {
    clean()
    unlink(root, recursive = TRUE, force = TRUE)
  }
  job
}

# The tests that killed the mutants of `session`, on the unmutated package.
start_session_canary <- function(pool, session, context, copy_package, timeout_seconds) {
  killed <- session$killed
  filters <- unique(session$filters)
  session$killed <- session$filters <- character()
  start_canary(
    pool, session, context, copy_package, timeout_seconds,
    test_filter = if (!anyNA(filters)) paste(filters, collapse = "|"),
    done = function(passed) {
      stop_session(pool, session)
      if (passed) {
        return(NULL)
      }
      doubt_mutants(pool, killed)
      pool$failed_canaries <- pool$failed_canaries + 1L
      if (pool$failed_canaries >= max_failed_canaries && !pool$closed) {
        abandon_session_pool(
          pool, "Mutants change the reused R sessions in ways that their cleanup does not undo."
        )
      }
    }
  )
}

# Record the outcome of a mutant's job in its session, and replace the session after
# `session_max_mutants`: the job then goes on with the canary run.
watch_mutant_job <- function(job, id, plan, pool, filter_from_tokens,
                             start_session_canary) {
  session <- job$proc$session
  session$mutants <- session$mutants + 1L
  finish <- job$on_exit
  timed_out <- job$on_timeout
  # No canary can run in a session that was killed or crashed.
  doubt_session <- function(ids) {
    doubt_mutants(pool, c(session$killed, ids))
    session$killed <- character()
  }
  job$on_timeout <- function(job) {
    timed_out(job)
    doubt_session(if (session$mutants > 1L || pool$closed) id)
  }
  job$on_exit <- function(job) {
    result <- finish(job)
    killed <- if (!isTRUE(result$passed)) id
    if (pool$closed || !session$r$is_alive()) {
      doubt_session(killed)
      return(result)
    }
    if (!is.null(killed)) {
      session$killed <- c(session$killed, killed)
      session$filters <- c(session$filters, canary_filters(
        job$proc$failed_file(), plan, filter_from_tokens
      ))
    }
    if (session$mutants < session_max_mutants) {
      return(result)
    }
    if (length(session$killed) == 0L) {
      stop_session(pool, session)
      return(result)
    }
    canary <- start_session_canary(session)
    if (!is_job(canary)) {
      return(result)
    }
    clean <- job$cleanup
    job$proc <- canary$proc
    job$deadline <- canary$deadline
    job$cleanup <- function() {
      clean()
      canary$cleanup()
    }
    job$on_exit <- function(job) {
      canary$on_exit(canary)
      result
    }
    job$on_timeout <- function(job) {
      canary$on_timeout(canary)
      # The job now ends as a hang, which is not the verdict of the mutant.
      doubt_mutants(pool, id)
    }
    NULL
  }
  job
}

# run_mutant_jobs() for session = "reuse". `start_one(id)` starts a mutant in the
# pool, and `start_new(id)` a fresh copy of it in a new R.
run_mutants_in_reused_sessions <- function(ids, start_one, start_new, test_plan,
                                           context, copy_package, timeout_seconds,
                                           workers) {
  pool <- context$session_pool
  canary <- function(session) {
    start_session_canary(pool, session, context, copy_package, timeout_seconds)
  }
  # Runs along with the first mutants, which run again if it fails.
  second_pass <- "unmutated package"
  start <- function(id) {
    if (identical(id, second_pass)) {
      session <- pool$idle[[which.max(vapply(pool$idle, function(s) s$passes, integer(1)))]]
      return(start_canary(
        pool, session, context, copy_package, timeout_seconds,
        test_filter = NULL,
        done = function(passed) {
          if (!passed) abandon_session_pool(pool, unmutated_failure(pool))
        }
      ))
    }
    job <- start_one(id)
    if (is_job(job) && is.list(job$proc)) {
      watch_mutant_job(
        job, id, test_plan[[id]], pool,
        test_framework(context$strategy)$filter_from_tokens, canary
      )
    } else {
      job
    }
  }
  results <- run_mutant_jobs(
    c(if (needs_second_pass(pool)) second_pass, ids), start, workers
  )[ids]

  to_check <- Filter(function(session) length(session$killed) > 0L, pool$idle)
  run_jobs(
    seq_along(to_check),
    function(i) {
      # Closing the pool already put its mutants in doubt.
      if (pool$closed) job_result(FALSE) else canary(to_check[[i]])
    },
    workers = workers
  )

  doubtful <- intersect(ids, pool$doubtful)
  if (length(doubtful) > 0L) {
    message(sprintf(
      "Running %d mutant%s again in a new R session, as a reused one may have affected %s.",
      length(doubtful), if (length(doubtful) == 1L) "" else "s",
      if (length(doubtful) == 1L) "it" else "them"
    ))
    results[doubtful] <- run_mutant_jobs(doubtful, start_new, workers)
  }
  results
}
