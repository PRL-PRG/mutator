# Internal planning and execution helpers for package mutants.

build_mutant_test_plan <- function(mutants, coverage_guided, coverage_map,
                                   pkg_dir, harness_args,
                                   filter_from_tokens = coverage_filter_regex) {
  plan <- list()
  if (!isTRUE(coverage_guided) || is.null(coverage_map)) {
    return(plan)
  }

  test_dir <- file.path(pkg_dir, "tests", "testthat")
  names_by_token <- test_file_names_by_token(test_dir)
  parsed <- new.env(parent = emptyenv())
  durations <- coverage_map$durations
  # The expected cost of running the whole suite, for scheduling.
  all_cost <- if (is.null(durations)) NA_real_ else Inf
  harness_tokens <- NULL
  harness_filter <- harness_args$filter
  if (!is.null(harness_filter) && length(harness_filter) == 1L && nzchar(harness_filter)) {
    all_tokens <- list_test_tokens(pkg_dir)
    harness_tokens <- all_tokens[grepl(harness_filter, all_tokens)]
  }

  for (id in names(mutants)) {
    loc <- mutants[[id]]$loc
    file_path <- loc$file_path
    selected <- if (is.null(file_path) || length(file_path) != 1L ||
      is.na(file_path) || !nzchar(file_path)) {
      "RUN_ALL"
    } else {
      select_test_files(
        coverage_map,
        basename(file_path),
        loc$start_line,
        loc$end_line
      )
    }

    if (identical(selected, "UNCOVERED")) {
      plan[[id]] <- list(action = "survived")
    } else if (identical(selected, "RUN_ALL")) {
      plan[[id]] <- list(action = "run", test_filter = NULL, cost = all_cost)
    } else {
      tokens <- unique(test_token_file(selected))
      if (!is.null(harness_tokens)) {
        tokens <- intersect(tokens, harness_tokens)
      }
      plan[[id]] <- if (length(tokens) > 0) {
        test_blocks <- select_test_blocks(selected, tokens, test_dir, names_by_token, parsed)
        prioritized <- prioritize_tests(tokens, test_blocks, names_by_token, durations)
        stages <- lapply(prioritized$stages, function(stage) {
          list(test_filter = filter_from_tokens(stage$tokens), test_blocks = stage$test_blocks)
        })
        c(
          list(action = "run"), stages[[1L]],
          list(
            next_stage = if (length(stages) > 1L) stages[[2L]],
            cost = prioritized$cost,
            share = prioritized$cost / sum(durations)
          )
        )
      } else {
        list(action = "run", test_filter = NULL, cost = all_cost)
      }
    }
  }
  plan
}

apply_equivalence_to_test_plan <- function(test_plan, equivalence_info) {
  equivalent_ids <- names(equivalence_info)[vapply(
    equivalence_info,
    function(info) isTRUE(info$equivalent),
    logical(1)
  )]
  for (id in equivalent_ids) {
    test_plan[[id]] <- list(action = "survived")
  }
  if (length(equivalent_ids) > 0) {
    message(sprintf(
      "  Skipping the test suite for %d equivalent mutant%s.",
      length(equivalent_ids), if (length(equivalent_ids) == 1L) "" else "s"
    ))
  }
  test_plan
}

analyze_package_mutant_equivalence <- function(mutants, enabled, config_dir,
                                               workers, batch_size = 25L) {
  started <- Sys.time()
  if (!enabled || length(mutants) == 0) {
    return(list(info = list(), elapsed = 0))
  }

  eq_input <- lapply(mutants, function(mutant) {
    list(
      mutation_info = mutant$info,
      mutant_file = mutant$mutant_file,
      src = mutant$src
    )
  })
  names(eq_input) <- names(mutants)
  api_config <- get_openai_config(dir = config_dir)

  files <- unique(vapply(eq_input, function(m) m$src, character(1)))
  file_ids <- lapply(files, function(src_file) {
    names(eq_input)[vapply(eq_input, function(m) identical(m$src, src_file), logical(1))]
  })
  n_batches <- sum(vapply(file_ids, function(ids) ceiling(length(ids) / batch_size), numeric(1)))

  message(sprintf(
    "Detecting equivalent mutants across %d batch%s...",
    n_batches, if (n_batches == 1L) "" else "es"
  ))
  eq_workers <- max(1, min(workers, n_batches))
  max_requests <- api_config$max_parallel_requests
  if ((is.null(max_requests) || is.na(max_requests)) && eq_workers > 1L) {
    detected <- query_api_parallel_limit(api_config)
    if (!is.na(detected)) {
      max_requests <- detected
      message(sprintf(
        "  Detected API parallel-request limit (%d); capping equivalence workers.",
        detected
      ))
    }
  }
  if (!is.null(max_requests) && !is.na(max_requests) && max_requests >= 1L) {
    eq_workers <- min(eq_workers, as.integer(max_requests))
  }

  queue <- new_api_queue(api_config, eq_workers)
  per_file <- vector("list", length(files))
  bar <- if (show_progress()) utils::txtProgressBar(min = 0, max = n_batches, style = 3)
  finished <- 0L
  tick <- function() {
    finished <<- finished + 1L
    if (!is.null(bar)) utils::setTxtProgressBar(bar, finished)
  }
  for (k in seq_along(files)) {
    local({
      index <- k
      start_equivalence_analysis(
        queue, files[[index]], eq_input[file_ids[[index]]], batch_size,
        report = FALSE, done = function(r) per_file[[index]] <<- r, on_batch = tick
      )
    })
  }
  run_api_queue(queue)
  if (!is.null(bar)) close(bar)

  info <- list()
  batches_total <- batches_failed <- 0L
  error_messages <- character(0)
  for (file_mutants in per_file) {
    file_batches <- attr(file_mutants, "eq_n_batches")
    failed_batches <- attr(file_mutants, "eq_failed_batches")
    batches_total <- batches_total + if (is.null(file_batches)) 1L else as.integer(file_batches)
    batches_failed <- batches_failed + if (is.null(failed_batches)) {
      0L
    } else {
      as.integer(failed_batches)
    }
    error_messages <- c(error_messages, attr(file_mutants, "eq_errors"))
    for (id in names(file_mutants)) {
      info[[id]] <- list(
        equivalent = file_mutants[[id]]$equivalent,
        equivalence_status = file_mutants[[id]]$equivalence_status,
        equivalence_reason = file_mutants[[id]]$equivalence_reason
      )
    }
  }

  if (batches_failed > 0L) {
    message(sprintf(
      paste0(
        "  Note: %d of %d equivalence batch(es) produced no verdicts ",
        "(API error/timeout or unparseable response); their mutants are ",
        "counted as Uncertain."
      ),
      batches_failed, batches_total
    ))
    distinct_errors <- unique(error_messages[nzchar(error_messages)])
    shown_errors <- utils::head(distinct_errors, 3L)
    for (error in shown_errors) {
      message(sprintf("    - %s", error))
    }
    if (length(distinct_errors) > length(shown_errors)) {
      message(sprintf(
        "    - ... and %d more distinct error(s)",
        length(distinct_errors) - length(shown_errors)
      ))
    }
  }

  list(
    info = info,
    elapsed = as.numeric(Sys.time() - started, units = "secs")
  )
}

start_mutant_job <- function(id, pkg_dir_list, test_plan, test_context,
                             timeout_seconds) {
  plan <- test_plan[[id]]
  if (!is.null(plan) && identical(plan$action, "survived")) {
    return("SURVIVED")
  }
  pkg_path <- pkg_dir_list[[id]]
  test_filter <- if (is.null(plan)) NULL else plan$test_filter
  next_stage <- plan$next_stage
  if (!is.null(next_stage)) {
    # Reduced before the first stage rewrites the same files.
    next_stage <- list(
      test_filter = next_stage$test_filter,
      files = reduced_test_lines(pkg_path, next_stage$test_blocks)
    )
  }
  write_test_files(pkg_path, reduced_test_lines(pkg_path, plan$test_blocks))
  tryCatch(
    start_package_tests(
      test_context,
      pkg_path,
      timeout_seconds = timeout_seconds,
      test_filter = test_filter,
      next_stage = next_stage
    ),
    error = function(e) {
      message <- tolower(conditionMessage(e))
      if (grepl("reached elapsed time limit|reached cpu time limit", message)) {
        "HANG"
      } else {
        "KILLED"
      }
    }
  )
}

mutant_status <- function(result) {
  if (is.character(result)) {
    result
  } else if (!is.null(result$hang)) {
    "HANG"
  } else if (isTRUE(result$passed)) {
    "SURVIVED"
  } else {
    "KILLED"
  }
}

run_mutant_jobs <- function(ids, start_one, workers) {
  results <- run_jobs(ids, start_one, workers = workers, progress = show_progress())
  lapply(results, mutant_status)
}

execute_package_mutants <- function(mutants, test_plan, test_context,
                                    timeout_seconds, workers,
                                    timeout_scale = NULL, copy_package = NULL) {
  started <- Sys.time()
  mutant_ids <- names(mutants)
  if (length(mutants) == 0) {
    return(list(results = list(), elapsed = 0))
  }

  pkg_dir_list <- lapply(mutants, function(mutant) mutant$pkg)
  names(pkg_dir_list) <- mutant_ids
  pool <- test_context$session_pool
  functions <- if (pool_active(pool) && pool$swap) swappable_functions(pool$pkg_dir)
  start_one <- function(id, context = test_context) {
    if (!is.null(functions)) {
      context$swap <- find_swap(functions, mutants[[id]])
    }
    start_mutant_job(
      id, pkg_dir_list, test_plan, context,
      mutant_timeout(timeout_seconds, timeout_scale, test_plan[[id]]$share)
    )
  }

  message(sprintf(
    "Running the test suites of %d mutant%s...",
    length(mutant_ids), if (length(mutant_ids) == 1L) "" else "s"
  ))
  runs <- Filter(function(plan) identical(plan$action, "run"), test_plan)
  n_reduced <- sum(vapply(runs, function(plan) {
    length(plan$test_blocks) + length(plan$next_stage$test_blocks) > 0L
  }, logical(1)))
  if (n_reduced > 0L) {
    message(sprintf(
      "  %d of them run only the test blocks that cover them.", n_reduced
    ))
  }
  n_staged <- sum(vapply(runs, function(plan) !is.null(plan$next_stage), logical(1)))
  if (n_staged > 0L) {
    message(sprintf(
      "  %d of them run their cheapest covering tests first.", n_staged
    ))
  }

  # Longest processing time first: the mutants expected to take longest start
  # first, so that they do not finish last on an otherwise idle pool.
  cost <- vapply(mutant_ids, function(id) {
    cost <- test_plan[[id]]$cost
    if (is.null(cost) || is.na(cost)) 0 else cost
  }, numeric(1))
  run_order <- mutant_ids[order(cost, decreasing = TRUE)]
  results <- if (pool_active(pool) && identical(pool$mode, "reuse")) {
    copies <- tempfile("mutator_rerun_")
    on.exit(unlink(copies, recursive = TRUE, force = TRUE), add = TRUE)
    src <- mutants[[1L]]$src
    run_mutants_in_reused_sessions(
      run_order, start_one,
      # The first run may have reduced the test files and changed the snapshots.
      start_new = function(id) {
        mutant <- mutants[[id]]
        pkg_dir_list[[id]] <<- copy_package(
          mutant$src, mutant$mutant_file, file.path(copies, id)
        )
        test_context$session_pool <- NULL
        start_one(id, test_context)
      },
      test_plan = test_plan, context = test_context,
      copy_package = function(root) copy_package(src, src, root),
      timeout_seconds = timeout_seconds, workers = workers
    )
  } else {
    run_mutant_jobs(run_order, start_one, workers)
  }
  names(results) <- run_order
  results <- results[mutant_ids]

  list(
    results = results,
    elapsed = as.numeric(Sys.time() - started, units = "secs")
  )
}
