# A job runs one mutant's processes in sequence (e.g. R CMD INSTALL, then the
# tests). When `proc` exits, `on_exit(job)` returns the final job_result(), or
# NULL after replacing `proc` with the next step's process. `deadline` covers
# all steps.

job_result <- function(passed, failure = NULL, hang = NULL) {
  list(passed = isTRUE(passed), failure = failure, hang = hang)
}

job_deadline <- function(timeout_seconds) {
  if (is.finite(timeout_seconds) && timeout_seconds > 0) {
    as.numeric(Sys.time()) + timeout_seconds
  } else {
    Inf
  }
}

new_job <- function(proc, deadline, timeout_message, cleanup = function() NULL) {
  job <- new.env(parent = emptyenv())
  job$proc <- proc
  job$deadline <- deadline
  job$timeout_message <- timeout_message
  job$on_exit <- function(job) job_result(FALSE, "No exit handler.")
  job$on_timeout <- NULL
  job$cleanup <- cleanup
  class(job) <- "mutator_job"
  job
}

is_job <- function(x) inherits(x, "mutator_job")

# processx does not use a shell, so it does not add ".exe" on Windows.
r_executable <- function(name) {
  file.path(
    R.home("bin"),
    if (.Platform$OS.type == "windows") paste0(name, ".exe") else name
  )
}

start_process <- function(command, args, stdout = NULL, env = NULL) {
  processx::process$new(
    command, args,
    stdout = stdout,
    stderr = if (is.null(stdout)) NULL else "2>&1",
    env = env,
    cleanup = TRUE,
    cleanup_tree = TRUE
  )
}

# Test suites may start their own processes, hence kill_tree().
kill_process <- function(proc) {
  killed <- tryCatch({
    proc$kill_tree()
    TRUE
  }, error = function(e) FALSE)
  if (!killed) {
    tryCatch(proc$kill(), error = function(e) NULL)
  }
  invisible(NULL)
}

# Returns the job's final result, or NULL while it is still running.
step_job <- function(job) {
  if (job$proc$is_alive()) {
    if (as.numeric(Sys.time()) < job$deadline) {
      return(NULL)
    }
    kill_process(job$proc)
    if (is.function(job$on_timeout)) {
      job$on_timeout(job)
    }
    return(job_result(FALSE, hang = job$timeout_message))
  }
  tryCatch(
    job$on_exit(job),
    error = function(e) job_result(FALSE, conditionMessage(e))
  )
}

wait_for_jobs <- function(jobs) {
  now <- as.numeric(Sys.time())
  until_deadline <- min(vapply(jobs, function(job) job$deadline - now, numeric(1)))
  wait_ms <- as.integer(1000 * max(0, min(until_deadline, 0.5)))
  targets <- lapply(jobs, function(job) {
    if (is.function(job$proc$poll_target)) job$proc$poll_target() else job$proc
  })
  processx::poll(unname(targets), wait_ms)
  invisible(NULL)
}

# `start_one(id)` returns a job, or a result directly when there is nothing to
# run. Results are in the order of `ids`.
run_jobs <- function(ids, start_one, workers = 1L, progress = FALSE) {
  n <- length(ids)
  results <- vector("list", n)
  names(results) <- ids
  pending <- seq_len(n)
  active <- list()
  done <- 0L

  bar <- if (isTRUE(progress) && n > 0L) {
    utils::txtProgressBar(min = 0, max = n, style = 3)
  } else {
    NULL
  }
  on.exit({
    for (job in active) {
      kill_process(job$proc)
      job$cleanup()
    }
    if (!is.null(bar)) close(bar)
  }, add = TRUE)

  finish <- function(index, result, started) {
    if (is.list(result)) {
      result$elapsed <- as.numeric(Sys.time()) - started
    }
    if (!is.null(result)) {
      results[[index]] <<- result
    }
    done <<- done + 1L
    if (!is.null(bar)) utils::setTxtProgressBar(bar, done)
  }

  repeat {
    while (length(active) < workers && length(pending) > 0L) {
      index <- pending[[1L]]
      pending <- pending[-1L]
      started <- as.numeric(Sys.time())
      # do.call() forces the id now: a lazy `ids[[index]]` would see later indices.
      job <- do.call(start_one, list(ids[[index]]))
      if (is_job(job)) {
        job$index <- index
        job$started <- started
        active[[as.character(index)]] <- job
      } else {
        finish(index, job, started)
      }
    }
    if (length(active) == 0L) {
      break
    }

    wait_for_jobs(active)
    for (key in names(active)) {
      job <- active[[key]]
      result <- step_job(job)
      if (!is.null(result)) {
        active[[key]] <- NULL
        job$cleanup()
        finish(job$index, result, job$started)
      }
    }
  }
  results
}

run_job_sync <- function(job) {
  if (!is_job(job)) {
    return(job)
  }
  run_jobs("job", function(id) job, workers = 1L)[[1L]]
}

show_progress <- function() {
  isTRUE(getOption("mutator.progress", interactive()))
}
