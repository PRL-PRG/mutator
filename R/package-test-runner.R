# Internal package-test strategy and execution helpers. The set of supported
# frameworks lives in the descriptor registry (see test-frameworks.R); the
# helpers here consult it for detection, resolution, and dispatch.

detect_package_test_strategy <- function(pkg_path) {
  for (framework in test_framework_registry()) {
    if (isTRUE(framework$detect(pkg_path))) {
      return(framework$id)
    }
  }
  stop(
    "No supported tests found. Expected 'tests/testthat', 'inst/tinytest', or a 'tests/' directory.",
    call. = FALSE
  )
}

resolve_package_test_strategy <- function(pkg_dir, strategy) {
  if (identical(strategy, "auto")) {
    return(detect_package_test_strategy(pkg_dir))
  }
  id <- user_strategy_id(strategy)
  if (is.null(id)) {
    stop(sprintf("Unknown test strategy '%s'.", strategy), call. = FALSE)
  }
  framework <- test_framework(id)
  if (!isTRUE(framework$available(pkg_dir))) {
    stop(framework$unavailable_message, call. = FALSE)
  }
  id
}

package_test_result <- function(passed, failure = NULL) {
  structure(isTRUE(passed), failure = failure)
}

covr_available <- function() requireNamespace("covr", quietly = TRUE)

prepare_package_test_context <- function(pkg_dir, strategy, cran, fail_fast,
                                         full_log, coverage_guided,
                                         session = "new", isolate = FALSE) {
  test_strategy <- resolve_package_test_strategy(pkg_dir, strategy)
  harness_args <- if (identical(test_strategy, "testthat")) {
    extract_harness_test_args(file.path(pkg_dir, "tests", "testthat.R"))
  } else {
    list()
  }

  framework <- test_framework(test_strategy)
  if (isTRUE(coverage_guided) && !isTRUE(framework$supports_coverage_guided)) {
    warning(sprintf(
      paste0(
        "coverage-guided optimisation requires the testthat strategy, but the ",
        "resolved strategy is '%s'; running the full test suite for every ",
        "mutant instead. Pass coverage_guided = FALSE to silence this warning."
      ),
      test_strategy
    ), call. = FALSE)
    coverage_guided <- FALSE
  }
  # covr is only suggested: coverage guidance is on by default, so without covr
  # fall back to the full suite with a note rather than failing or warning.
  if (isTRUE(coverage_guided) && !covr_available()) {
    message(
      "Coverage-guided test selection needs the 'covr' package, which is not ",
      "installed; running the full test suite for every mutant instead. ",
      "Install covr to speed this up, or pass coverage_guided = FALSE to ",
      "silence this message."
    )
    coverage_guided <- FALSE
  }

  template <-if (isTRUE(framework$needs_install)) {
    build_installed_template(pkg_dir)
  } else {
    list(lib = NULL, pkg_name = NULL, has_libs = FALSE)
  }

  list(
    strategy = test_strategy,
    harness_args = harness_args,
    cran = cran,
    fail_fast = fail_fast,
    full_log = full_log,
    coverage_guided = coverage_guided,
    template_lib = template$lib,
    template_pkg_name = template$pkg_name,
    template_has_libs = template$has_libs,
    session_pool = resolve_session_pool(session, framework, pkg_dir, isolate)
  )
}

cleanup_package_test_context <- function(context) {
  if (!is.null(context$session_pool)) {
    close_session_pool(context$session_pool)
  }
  if (!is.null(context$template_lib)) {
    unlink(context$template_lib, recursive = TRUE, force = TRUE)
  }
  invisible(NULL)
}

# `body` runs in a callr subprocess, or with a `session_pool` in one of its sessions,
# loads the package and returns the number of failing tests.
start_dev_tests_job <- function(pkg_path, timeout_seconds, full_log, body, args,
                                framework_label = "test", session_pool = NULL, swap = NULL) {
  out_file <- tempfile("mutator_devtest_out_")
  proc <- tryCatch(
    if (!pool_active(session_pool)) {
      callr::r_bg(body, args = args, stdout = out_file, stderr = "2>&1")
    } else {
      start_session_process(session_pool, body, args, out_file, swap)
    },
    error = function(e) e
  )
  if (inherits(proc, "error")) {
    unlink(out_file)
    failure <- paste0("Could not start test subprocess: ", conditionMessage(proc))
    message("Test error: ", conditionMessage(proc))
    return(job_result(FALSE, failure))
  }

  show_output <- function() {
    if (full_log) {
      output <- tryCatch(readLines(out_file, warn = FALSE), error = function(e) character(0))
      if (length(output) > 0) {
        message(paste(output, collapse = "\n"))
      }
    }
  }

  job <- new_job(
    proc,
    deadline = job_deadline(timeout_seconds),
    timeout_message = sprintf(
      "reached elapsed time limit: %s run exceeded the mutant timeout",
      framework_label
    ),
    cleanup = function() unlink(out_file)
  )
  job$on_timeout <- function(job) show_output()
  job$on_exit <- function(job) {
    show_output()
    result <- tryCatch(job$proc$get_result(), error = function(e) e)
    if (inherits(result, "error")) {
      failure <- paste0(framework_label, " run failed: ", conditionMessage(result))
      if (full_log) {
        message("Test error: ", conditionMessage(result))
      }
      return(job_result(FALSE, failure))
    }
    failure <- if (result > 0) {
      sprintf("%s reported %d failing test(s).", framework_label, result)
    } else {
      NULL
    }
    final <- job_result(result == 0, failure)
    final$test_seconds <- attr(result, "test_seconds")
    final
  }
  job
}

# Callers recognise a HANG by the "reached elapsed time limit" error.
as_package_test_result <- function(final) {
  if (!is.null(final$hang)) {
    stop(final$hang)
  }
  package_test_result(final$passed, final$failure)
}

run_testthat_package_tests <- function(...) {
  as_package_test_result(run_job_sync(start_testthat_tests(...)))
}

# `next_stage`, when supplied, is the second stage of a prioritized run (see
# prioritize_tests()): list(test_filter, files = reduced lines by file name). It
# runs after the first stage passes; a failure makes test_dir() throw.
start_testthat_tests <- function(pkg_path, timeout_seconds, harness_args,
                                 cran, fail_fast, full_log, test_filter = NULL,
                                 next_stage = NULL, session_pool = NULL, swap = NULL) {
  effective_args <- harness_args
  if (!is.null(test_filter)) {
    effective_args$filter <- test_filter
  }
  if (!is.null(next_stage)) {
    next_args <- harness_args
    next_args$filter <- next_stage$test_filter
    next_stage <- list(harness_args = next_args, files = next_stage$files)
  }

  start_dev_tests_job(
    pkg_path = pkg_path,
    timeout_seconds = timeout_seconds,
    full_log = full_log,
    body = function(pkg_path, not_cran, fail_fast, harness_args, next_stage,
                    preloaded = FALSE) {
      # nocov start
      Sys.setenv(NOT_CRAN = not_cran)
      if (fail_fast) {
        Sys.setenv(TESTTHAT_MAX_FAILS = "1")
      } else {
        Sys.unsetenv("TESTTHAT_MAX_FAILS")
      }
      oldwd <- getwd()
      on.exit(setwd(oldwd), add = TRUE)
      setwd(pkg_path)
      if (!preloaded) {
        suppressMessages(pkgload::load_all(".", quiet = TRUE))
      }
      reporter_file <- tempfile("mutator_reporter_")
      on.exit(unlink(reporter_file), add = TRUE)
      run_tests <- function(args) {
        reporter <- testthat::ProgressReporter$new(file = reporter_file)
        # Failing fast, the run stops in the file that fails.
        on.exit(if (fail_fast && isTRUE(reporter$n_fail > 0L)) {
          options(mutator.failed_file = reporter$file_name)
        })
        do.call(testthat::test_dir, c(list("tests/testthat", reporter = reporter), args))
      }
      # A reduced run drops the snapshots of the tests it did not run: keep them
      # for the second stage.
      snaps <- file.path("tests", "testthat", "_snaps")
      snaps_backup <- tempfile("mutator_snaps_")
      if (!is.null(next_stage) && dir.exists(snaps)) {
        dir.create(snaps_backup)
        file.copy(snaps, snaps_backup, recursive = TRUE)
      }
      on.exit(unlink(snaps_backup, recursive = TRUE), add = TRUE)
      results <- run_tests(harness_args)
      test_seconds <- 0
      if (!is.null(next_stage)) {
        if (dir.exists(snaps_backup)) {
          unlink(snaps, recursive = TRUE)
          file.copy(file.path(snaps_backup, "_snaps"), dirname(snaps), recursive = TRUE)
        }
        # As write_test_files(): a rename never writes through a link.
        for (name in names(next_stage$files)) {
          path <- file.path("tests", "testthat", name)
          reduced <- tempfile("reduced_", tmpdir = dirname(path), fileext = ".R")
          writeLines(next_stage$files[[name]], reduced, useBytes = TRUE)
          if (!file.rename(reduced, path)) {
            stop("Could not write the reduced test file ", path)
          }
        }
        test_seconds <- sum(as.data.frame(results)$real)
        results <- run_tests(next_stage$harness_args)
      }
      # The time spent in tests, to tell it from the fixed cost of a run.
      structure(
        sum(results$failed),
        test_seconds = test_seconds + sum(as.data.frame(results)$real)
      )
      # nocov end
    },
    args = list(
      pkg_path = pkg_path,
      not_cran = if (cran) "false" else "true",
      fail_fast = fail_fast,
      harness_args = effective_args,
      next_stage = next_stage
    ),
    framework_label = "testthat",
    session_pool = session_pool,
    swap = swap
  )
}

# tinytest dev-mode runner: load the (mutant) package and run its tests under
# inst/tinytest in a fresh subprocess. `test_filter`, when supplied, is a
# run_test_dir() `pattern` selecting a subset of test files (coverage-guided
# selection; NULL runs them all). `at_home = !cran` is the tinytest analog of
# NOT_CRAN: at-home-only tests run outside CRAN mode. Returns a
# job via the shared subprocess helper.
run_tinytest_package_tests <- function(...) {
  as_package_test_result(run_job_sync(start_tinytest_tests(...)))
}

start_tinytest_tests <- function(pkg_path, timeout_seconds, cran, full_log,
                                 test_filter = NULL, next_stage = NULL,
                                 session_pool = NULL, swap = NULL) {
  start_dev_tests_job(
    pkg_path = pkg_path,
    timeout_seconds = timeout_seconds,
    full_log = full_log,
    body = function(pkg_path, not_cran, at_home, test_filter, next_filter,
                    preloaded = FALSE) {
      # nocov start
      if (!requireNamespace("tinytest", quietly = TRUE)) {
        stop("The 'tinytest' package is required to run this package's tests.")
      }
      Sys.setenv(NOT_CRAN = not_cran)
      oldwd <- getwd()
      on.exit(setwd(oldwd), add = TRUE)
      setwd(pkg_path)
      if (!preloaded) {
        suppressMessages(pkgload::load_all(".", quiet = TRUE))
      }
      if (is.null(test_filter)) {
        test_filter <- "^test.*\\.[rR]$"
      }
      n_failed <- 0L
      test_seconds <- 0
      # The second stage, if any, only runs once the first one passes.
      for (pattern in c(test_filter, next_filter)) {
        results <- tinytest::run_test_dir(
          "inst/tinytest",
          pattern = pattern,
          at_home = at_home,
          verbose = 0
        )
        failed <- !vapply(results, isTRUE, logical(1))
        n_failed <- sum(failed)
        test_seconds <- test_seconds + attr(results, "duration")
        if (n_failed > 0L) {
          options(mutator.failed_file = attr(results[[which(failed)[[1L]]]], "file"))
          break
        }
      }
      structure(n_failed, test_seconds = test_seconds)
      # nocov end
    },
    args = list(
      pkg_path = pkg_path,
      not_cran = if (cran) "false" else "true",
      at_home = !isTRUE(cran),
      test_filter = test_filter,
      next_filter = next_stage$test_filter
    ),
    framework_label = "tinytest",
    session_pool = session_pool,
    swap = swap
  )
}

start_package_tests <- function(context, pkg_path, timeout_seconds = NA_real_,
                                test_filter = NULL, next_stage = NULL) {
  framework <- test_framework(context$strategy)
  framework$start(context, pkg_path, timeout_seconds, test_filter, next_stage = next_stage)
}

# If the tests only fail in a session of the pool, do without the pool.
run_baseline_tests <- function(context, pkg_dir) {
  run <- function(context) {
    as_package_test_result(run_job_sync(start_unmutated_tests(context, pkg_dir)))
  }
  passed <- run(context)
  pool <- context$session_pool
  if (!isTRUE(passed) && pool_active(pool)) {
    context$session_pool <- NULL
    passed <- run(context)
    if (isTRUE(passed)) {
      abandon_session_pool(pool, unmutated_failure(pool))
    }
  }
  passed
}

package_has_native_sources <- function(pkg_dir) {
  src_dir <- file.path(pkg_dir, "src")
  dir.exists(src_dir) && length(list.files(
    src_dir,
    pattern = "\\.(c|cc|cpp|cxx|f|for|f90|f95|m|mm)$",
    ignore.case = TRUE
  )) > 0L
}

prepare_testthat_native_code <- function(pkg_dir) {
  if (!package_has_native_sources(pkg_dir)) {
    return(invisible(NULL))
  }

  result <- tryCatch(
    callr::r(
      function(pkg_dir) {
        # nocov start
        pkgload::load_all(
          pkg_dir,
          compile = TRUE,
          attach = FALSE,
          export_all = FALSE,
          helpers = FALSE,
          attach_testthat = FALSE,
          quiet = TRUE
        )
        invisible(NULL)
        # nocov end
      },
      args = list(pkg_dir = pkg_dir)
    ),
    error = function(e) e
  )
  if (inherits(result, "error")) {
    stop(sprintf(
      "Could not compile native code after the coverage baseline: %s",
      conditionMessage(result)
    ), call. = FALSE)
  }
  invisible(NULL)
}

run_package_baseline <- function(pkg_dir, context, coverage_guided,
                                 coverage_backend) {
  coverage_map <- NULL
  framework <- test_framework(context$strategy)
  elapsed <- system.time({
    if (isTRUE(coverage_guided)) {
      # The coverage map is built against a covr-instrumented *installed* copy, so
      # it would not surface a dev-mode (load_all) divergence such as S4 dispatch
      # on '...'-generics. For the dev-mode tinytest strategy, probe a full dev run
      # first so such a package fails loudly here rather than silently mis-verdicting
      # every mutant. (testthat keeps its existing behaviour.)
      if (identical(context$strategy, "tinytest")) {
        probe <- run_baseline_tests(context, pkg_dir)
        if (!isTRUE(probe)) {
          failure <- attr(probe, "failure")
          stop(sprintf(
            paste0(
              "tinytest dev-mode baseline failed (%s). If this is a load_all S4 ",
              "dispatch issue, use strategy = \"tinytest-installed\"."
            ),
            if (is.null(failure)) "no additional details" else failure
          ), call. = FALSE)
        }
      }
      coverage_map <- framework$build_coverage_map(
        pkg_dir,
        backend = coverage_backend,
        cran = context$cran
      )
      if (!covr_follows_nested_functions()) {
        coverage_map <- mark_untraced_functions(coverage_map, pkg_dir)
      }
      # covr builds an instrumented temporary copy and therefore does not leave
      # compiled objects in the source package. Dev-mode mutant copies share src/,
      # so compile it once before parallel workers can race over the same outputs.
      # Install-based strategies compile per mutant, so this is unnecessary there.
      if (!isTRUE(framework$needs_install)) {
        prepare_testthat_native_code(pkg_dir)
      }
      passed <- TRUE
    } else {
      passed <- run_baseline_tests(context, pkg_dir)
    }
  })

  if (!isTRUE(passed)) {
    failure <- attr(passed, "failure")
    if (is.null(failure)) {
      failure <- "No additional details captured."
    }
    strategy_hint <- if (identical(context$strategy, "installed-tests")) {
      paste0(
        " In fallback mode, mutator installs the package with '--install-tests' and runs ",
        "tools::testInstalledPackage(..., types = 'tests')."
      )
    } else if (identical(context$strategy, "tinytest")) {
      paste0(
        " The tinytest strategy loads the package with pkgload::load_all(); if the failure ",
        "stems from that (e.g. S4 methods on '...'-dispatching base generics such as seq() ",
        "that load_all() does not dispatch), try strategy = \"tinytest-installed\", which ",
        "runs the tests against an installed copy."
      )
    } else {
      ""
    }
    stop(sprintf(
      "Baseline test suite failed under strategy '%s'.\n  Details: %s%s",
      context$strategy, failure, strategy_hint
    ))
  }

  list(
    elapsed = unname(as.numeric(elapsed[["elapsed"]])),
    coverage_map = coverage_map
  )
}

create_calibration_package <- function(worker, root, pkg_dir, source_file,
                                       isolate, test_strategy) {
  create_mutant_package_copy(
    pkg_dir = pkg_dir,
    src_file = source_file,
    mutated_file = source_file,
    target_root = file.path(root, sprintf("w%d", worker)),
    isolate = isolate,
    test_strategy = test_strategy
  )
}

# Returns list(timeout, scale, passed): `passed` is whether calibration ran and all
# its runs passed; `timeout` is the global mutant timeout; `scale`,
# NULL with an explicit timeout, sizes per-mutant timeouts (see mutant_timeout()):
# `contended` is the suite time under load and `floor` covers a run's fixed
# cost (process start, load_all, helpers), measured in calibration as the time
# outside tests.
determine_mutant_timeout <- function(explicit_timeout, baseline_seconds,
                                     workers, mutants, pkg_dir, source_files,
                                     isolate, test_context, full_log,
                                     multiplier = 1.5, floor_seconds = 20) {
  contended_seconds <- baseline_seconds
  fixed_seconds <- NA_real_
  passed <- FALSE
  if (is.null(explicit_timeout) && workers > 1 && length(mutants) > 0) {
    calibration_packages <- rep(list(pkg_dir), workers)
    if (isTRUE(isolate) && length(source_files) > 0) {
      calibration_root <- tempfile("mut_calib_")
      dir.create(calibration_root)
      on.exit(unlink(calibration_root, recursive = TRUE, force = TRUE), add = TRUE)
      calibration_packages <- lapply(
        seq_len(workers),
        create_calibration_package,
        root = calibration_root,
        pkg_dir = pkg_dir,
        source_file = source_files[[1L]],
        isolate = isolate,
        test_strategy = test_context$strategy
      )
    }
    # Mutants run in both ways.
    pool <- test_context$session_pool
    on_base <- (pool_active(pool) && pool$swap) & seq_len(workers) %% 2L == 0L
    calibration <- tryCatch(
      run_jobs(
        seq_len(workers),
        function(i) {
          start_unmutated_tests(test_context, calibration_packages[[i]], on_base = on_base[[i]])
        },
        workers = workers
      ),
      error = function(e) NULL
    )
    run_passed <- vapply(calibration, function(result) {
      is.list(result) && isTRUE(result$passed)
    }, logical(1))
    passed <- length(calibration) > 0L && all(run_passed[!on_base])
    if (passed && !all(run_passed)) {
      pool$swap <- FALSE
    }
    run_seconds <- function(field) {
      vapply(calibration, function(result) {
        value <- if (is.list(result)) result[[field]]
        if (is.numeric(value) && length(value) == 1L) value else NA_real_
      }, numeric(1))
    }
    elapsed <- run_seconds("elapsed")
    outside_tests <- (elapsed - run_seconds("test_seconds"))[!on_base]
    elapsed <- elapsed[is.finite(elapsed)]
    if (length(elapsed) > 0) {
      contended_seconds <- max(elapsed, baseline_seconds)
    }
    outside_tests <- outside_tests[is.finite(outside_tests)]
    if (length(outside_tests) > 0) {
      fixed_seconds <- stats::median(outside_tests)
    }
  }

  derived_timeout <- contended_seconds * multiplier
  timeout <- if (is.null(explicit_timeout)) {
    max(derived_timeout, floor_seconds)
  } else {
    explicit_timeout
  }
  if (!is.finite(timeout) || timeout <= 0) {
    stop("Could not derive a valid timeout from baseline execution.", call. = FALSE)
  }
  # Twice the fixed cost: a prioritized run sources the helpers twice.
  mutant_floor <- max(floor_seconds, 2 * fixed_seconds, na.rm = TRUE)
  scale <- if (is.null(explicit_timeout)) {
    list(contended = contended_seconds, floor = mutant_floor)
  }

  if (full_log) {
    source <- if (!is.null(explicit_timeout)) {
      "explicit"
    } else if (timeout > derived_timeout) {
      sprintf("contended baseline x %.2f, floor %.2fs", multiplier, floor_seconds)
    } else {
      sprintf("contended baseline x %.2f", multiplier)
    }
    message(sprintf(
      paste0(
        "Baseline runtime: %.2fs (solo) / %.2fs (contended x%d) | ",
        "Mutant timeout: %.2fs (%s)"
      ),
      baseline_seconds, contended_seconds, workers, timeout, source
    ))
    if (!is.null(scale)) {
      message(sprintf(
        paste0(
          "Mutants that run part of the suite: timeout %.2fs + %g x their ",
          "expected time (fixed cost per run: %s)"
        ),
        mutant_floor, mutant_timeout_margin,
        if (is.finite(fixed_seconds)) sprintf("%.2fs", fixed_seconds) else "not measured"
      ))
    }
  }
  list(timeout = timeout, scale = scale, passed = passed)
}

# On mutator's own suite, a run took at most the fixed cost plus 1.3 times its
# expected time.
mutant_timeout_margin <- 3

# `share` is the mutant's expected share of the suite's test time (see
# build_mutant_test_plan()); without one, the mutant gets the global timeout.
mutant_timeout <- function(timeout, scale, share) {
  if (is.null(scale) || is.null(share) || !is.finite(share)) {
    return(timeout)
  }
  min(timeout, scale$floor + mutant_timeout_margin * share * scale$contended)
}

# Two steps sharing one deadline: install the mutant into a throwaway library,
# then run `make_runner_lines()` with Rscript, which must quit with status 0
# when the suite passes.
start_installed_tests_job <- function(pkg_path, timeout_seconds, template_lib,
                                      template_has_libs, cran, make_runner_lines,
                                      exec_error_prefix, fail_message,
                                      test_filter = NULL) {
  deadline <- job_deadline(timeout_seconds)

  pkg_name <- tryCatch(get_package_name(pkg_path), error = function(e) e)
  if (inherits(pkg_name, "error")) {
    message("Package metadata error: ", conditionMessage(pkg_name))
    return(job_result(
      FALSE,
      paste0("Cannot read package metadata: ", conditionMessage(pkg_name))
    ))
  }

  temp_lib <- tempfile("mutator_lib_")
  temp_out <- tempfile("mutator_test_out_")
  install_log <- tempfile("mutator_install_log_")
  runner <- tempfile("mutator_test_runner_", fileext = ".R")
  dir.create(temp_lib, recursive = TRUE, showWarnings = FALSE)
  dir.create(temp_out, recursive = TRUE, showWarnings = FALSE)
  cleanup <- function() {
    unlink(c(temp_lib, temp_out), recursive = TRUE, force = TRUE)
    unlink(c(install_log, runner))
  }

  # When a prebuilt template library exists, install only the (mutated) R code
  # and tests with --no-libs and restore the template's compiled libs/ below.
  # This skips recompiling C/C++ on every mutant. Without a template (e.g. a
  # pure-R package), a normal install is used.
  use_template <- !is.null(template_lib)
  install_args <- c(
    "CMD", "INSTALL",
    "--install-tests",
    "--no-multiarch",
    if (use_template) c("--no-libs", "--no-test-load"),
    paste0("--library=", temp_lib),
    pkg_path
  )
  proc <- tryCatch(
    start_process(r_executable("R"), install_args, stdout = install_log),
    error = function(e) e
  )
  if (inherits(proc, "error")) {
    cleanup()
    message("Install error: ", conditionMessage(proc))
    return(job_result(
      FALSE,
      paste0("Installation command failed: ", conditionMessage(proc))
    ))
  }

  job <- new_job(
    proc,
    deadline = deadline,
    timeout_message = "reached elapsed time limit: package installation exceeded the mutant timeout",
    cleanup = cleanup
  )

  run_tests <- function(job) {
    if (!identical(as.integer(job$proc$get_exit_status()), 0L)) {
      message("Install error while installing mutant package: ", pkg_name)
      install_output <- tryCatch(readLines(install_log, warn = FALSE), error = function(e) character(0))
      if (length(install_output) > 0) {
        message(paste(utils::tail(install_output, 10), collapse = "\n"))
      }
      return(job_result(FALSE, paste0(
        "Installation failed for package '", pkg_name,
        "'. Ensure runtime/test dependencies are installed and package sources are valid."
      )))
    }

    # Restore the prebuilt shared objects from the template (--no-libs left the
    # installed package without a libs/ directory). Skipped for pure-R packages.
    if (use_template && template_has_libs) {
      restored <- tryCatch(
        file.copy(
          file.path(template_lib, pkg_name, "libs"),
          file.path(temp_lib, pkg_name),
          recursive = TRUE
        ),
        error = function(e) FALSE
      )
      if (!isTRUE(all(restored))) {
        message("Install error: failed to restore libs/ from template for package: ", pkg_name)
        return(job_result(FALSE, "Could not restore prebuilt shared objects from the install template."))
      }
    }

    if (as.numeric(Sys.time()) >= job$deadline) {
      return(job_result(
        FALSE,
        hang = "reached elapsed time limit: package installation exhausted the mutant timeout"
      ))
    }

    # R_LIBS: tools::testInstalledPackage() starts its own R processes.
    writeLines(make_runner_lines(pkg_name, temp_lib, temp_out, cran, test_filter), runner)
    env <- Sys.getenv()
    env[["R_LIBS"]] <- paste(c(temp_lib, .libPaths()), collapse = .Platform$path.sep)
    test_proc <- tryCatch(
      start_process(r_executable("Rscript"), c("--vanilla", runner), env = env),
      error = function(e) e
    )
    if (inherits(test_proc, "error")) {
      message("Test execution error: ", conditionMessage(test_proc))
      return(job_result(FALSE, paste0(exec_error_prefix, conditionMessage(test_proc))))
    }

    job$proc <- test_proc
    job$timeout_message <- "reached elapsed time limit: installed-package tests exceeded the mutant timeout"
    job$on_exit <- function(job) {
      passed <- identical(as.integer(job$proc$get_exit_status()), 0L)
      final <- job_result(passed, if (!passed) fail_message(pkg_name))
      seconds_file <- file.path(temp_out, "test_seconds")
      if (file.exists(seconds_file)) {
        final$test_seconds <- as.numeric(readLines(seconds_file))
      }
      final
    }
    NULL
  }
  job$on_exit <- run_tests
  job
}

as_install_result <- function(final) {
  if (!is.null(final$hang)) {
    stop(final$hang)
  }
  list(passed = final$passed, failure = final$failure)
}

# Generic installed-tests runner: install the mutant, then run
# tools::testInstalledPackage(..., types = "tests"). This is the framework-
# agnostic fallback used for any tests/ layout. Kept as a thin wrapper over
# start_installed_tests_job() so its behaviour (and error strings) are unchanged and
# its branches remain unit-testable directly.
run_installed_pkg_tests <- function(...) {
  as_install_result(run_job_sync(start_installed_pkg_tests(...)))
}

start_installed_pkg_tests <- function(pkg_path, timeout_seconds,
                                      template_lib, template_has_libs, cran) {
  start_installed_tests_job(
    pkg_path = pkg_path,
    timeout_seconds = timeout_seconds,
    template_lib = template_lib,
    template_has_libs = template_has_libs,
    cran = cran,
    make_runner_lines = function(pkg_name, temp_lib, temp_out, cran, test_filter) {
      c(
        sprintf("Sys.setenv(NOT_CRAN = %s)", deparse(if (cran) "false" else "true")),
        sprintf(
          "status <- tools::testInstalledPackage(pkg = %s, lib.loc = %s, outDir = %s, types = \"tests\")",
          deparse(pkg_name), deparse(temp_lib), deparse(temp_out)
        ),
        "if (!is.numeric(status)) status <- 1L",
        "quit(save = \"no\", status = as.integer(status))"
      )
    },
    exec_error_prefix = "Installed-package test execution failed: ",
    fail_message = function(pkg_name) {
      paste0(
        "Installed package tests failed for '", pkg_name,
        "'. Check files under tests/ and verify dependencies required by tests are available."
      )
    }
  )
}

# Install-based tinytest runner: install the mutant, then run
# tinytest::test_package() against the installed package. Used as the fallback
# when the fast dev-mode (load_all) tinytest runner diverges from an installed
# package -- notably S4 methods on ...-dispatching base generics such as seq(),
# which pkgload::load_all() does not dispatch (see run_tinytest_package_tests).
# `test_filter`, when supplied, is a run_test_dir() `pattern` selecting a subset
# of test files (for coverage-guided selection). test_package() errors on a
# failing suite in a non-interactive session, so the subprocess exit status
# reflects pass/fail.
run_tinytest_installed_package_tests <- function(...) {
  as_install_result(run_job_sync(start_tinytest_installed_tests(...)))
}

start_tinytest_installed_tests <- function(pkg_path, timeout_seconds,
                                           template_lib, template_has_libs,
                                           cran, test_filter = NULL,
                                           next_stage = NULL) {
  start_installed_tests_job(
    pkg_path = pkg_path,
    timeout_seconds = timeout_seconds,
    template_lib = template_lib,
    template_has_libs = template_has_libs,
    cran = cran,
    test_filter = test_filter,
    make_runner_lines = function(pkg_name, temp_lib, temp_out, cran, test_filter) {
      # test_package() throws on a failure, so the second stage, if any, only runs
      # once the first one passes.
      patterns <- if (is.null(test_filter)) {
        ""
      } else {
        sprintf(
          ", pattern = %s",
          vapply(c(test_filter, next_stage$test_filter), deparse, character(1), width.cutoff = 500L)
        )
      }
      c(
        sprintf("Sys.setenv(NOT_CRAN = %s)", deparse(if (cran) "false" else "true")),
        "ok <- tryCatch({",
        "  seconds <- 0",
        sprintf(
          "  seconds <- seconds + attr(tinytest::test_package(%s, lib.loc = %s, at_home = %s%s), \"duration\")",
          deparse(pkg_name), deparse(temp_lib), deparse(!isTRUE(cran)), patterns
        ),
        sprintf("  writeLines(format(seconds), %s)", deparse(file.path(temp_out, "test_seconds"))),
        "  TRUE",
        "}, error = function(e) FALSE)",
        "quit(save = \"no\", status = if (isTRUE(ok)) 0L else 1L)"
      )
    },
    exec_error_prefix = "Installed tinytest test execution failed: ",
    fail_message = function(pkg_name) {
      paste0(
        "Installed tinytest tests failed for '", pkg_name,
        "'. Check files under inst/tinytest/ and verify dependencies required by tests are available."
      )
    }
  )
}


# Install the unmutated package once into a throwaway "template" library so each
# mutant can be installed with --no-libs and reuse these compiled objects rather
# than recompiling C/C++ every time. Extracted from mutate_package() so the
# build-failure branch is unit-testable. Returns list(lib, pkg_name, has_libs); a
# failed template build (the unmutated package does not install/compile) is fatal
# and raised as an error.
build_installed_template <- function(pkg_dir) {
  pkg_name <- get_package_name(pkg_dir)
  template_lib <- tempfile("mutator_template_lib_")
  dir.create(template_lib, recursive = TRUE, showWarnings = FALSE)
  r_bin <- file.path(R.home("bin"), "R")
  out <- tryCatch(
    suppressWarnings(system2(
      r_bin,
      args = c(
        "CMD", "INSTALL", "--install-tests", "--no-multiarch",
        paste0("--library=", template_lib), pkg_dir
      ),
      stdout = TRUE, stderr = TRUE
    )),
    error = function(e) e
  )
  status <- if (inherits(out, "error")) {
    1L
  } else {
    s <- attr(out, "status")
    if (is.null(s)) 0L else as.integer(s)
  }
  if (!identical(status, 0L)) {
    detail <- if (inherits(out, "error")) {
      conditionMessage(out)
    } else {
      paste(utils::tail(out, 10), collapse = "\n")
    }
    stop(sprintf(
      "Could not build the install template (the unmutated package failed to install/compile).\n  %s",
      detail
    ), call. = FALSE)
  }
  list(
    lib = template_lib,
    pkg_name = pkg_name,
    has_libs = dir.exists(file.path(template_lib, pkg_name, "libs"))
  )
}
