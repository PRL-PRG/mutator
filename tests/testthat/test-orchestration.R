test_that("mutate_package handles empty test results as killed mutants", {
    mutate_package <- resolve_mutator_fn("mutate_package")

    pkg_info <- create_test_package("testMutatorEmptyResults")
    on.exit(cleanup_test_package(pkg_info), add = TRUE)

    mutation_dir <- tempfile("mutations_mock_")
    dir.create(mutation_dir, recursive = TRUE)
    on.exit(unlink(mutation_dir, recursive = TRUE), add = TRUE)

    mut_path <- file.path(mutation_dir, "my_abs.R_001.R")
    writeLines("my_abs <- function(x) x", mut_path)

    testthat::local_mocked_bindings(
        mutate_file = function(...) {
            list(list(path = mut_path, info = "mock mutation"))
        },
        .package = "mutator"
    )
    testthat::local_mocked_bindings(
        run_mutant_jobs = function(ids, start_one, workers) lapply(ids, function(...) list()),
        .package = "mutator"
    )

    result <- mutate_package(
        pkg_dir = pkg_info$pkg_dir,
        cores = 1,
        isFullLog = TRUE,
        mutation_dir = mutation_dir
    )

    expect_true(is.list(result))
    expect_true(length(result$test_results) >= 1)
    expect_true(all(vapply(result$test_results, function(x) identical(x, "KILLED"), logical(1))))
})

# A job running `Rscript -e <code>`, whose final result reports `id`.
rscript_job <- function(id, code, timeout = NA) {
    job <- new_job(
        start_process(r_executable("Rscript"), c("-e", code)),
        deadline = job_deadline(timeout),
        timeout_message = paste("timed out:", id)
    )
    job$on_exit <- function(job) {
        job_result(identical(job$proc$get_exit_status(), 0L), id)
    }
    job
}

test_that("run_jobs runs at most `workers` jobs at once and keeps the order of ids", {
    ids <- paste0("j", 1:4)
    elapsed <- system.time(
        res <- run_jobs(ids, function(id) rscript_job(id, "Sys.sleep(1)"), workers = 2)
    )[["elapsed"]]
    expect_identical(names(res), ids)
    expect_identical(unname(vapply(res, `[[`, "", "failure")), ids)
    expect_true(all(vapply(res, `[[`, logical(1), "passed")))
    # Two rounds of 1 s: concurrent, but never more than two at once.
    expect_gt(elapsed, 1.9)
    expect_lt(elapsed, 3.9)
})

test_that("run_jobs kills a job at its deadline and reports a HANG", {
    elapsed <- system.time(
        res <- run_jobs("slow", function(id) rscript_job(id, "Sys.sleep(60)", timeout = 1))
    )[["elapsed"]]
    expect_identical(res$slow$hang, "timed out: slow")
    expect_false(res$slow$passed)
    expect_lt(elapsed, 10)
})

test_that("run_jobs runs multi-step jobs and passes through non-job results", {
    two_steps <- function(id) {
        job <- rscript_job(id, "invisible(NULL)")
        job$on_exit <- function(job) {
            job$proc <- start_process(r_executable("Rscript"), c("-e", "quit(status = 3)"))
            job$on_exit <- function(job) {
                job_result(FALSE, paste("second step exited with", job$proc$get_exit_status()))
            }
            NULL
        }
        job
    }
    cleaned <- FALSE
    res <- run_jobs(c("a", "b"), function(id) {
        if (identical(id, "a")) {
            job <- two_steps(id)
            job$cleanup <- function() cleaned <<- TRUE
            job
        } else {
            "SURVIVED"
        }
    }, workers = 2)
    expect_identical(res$a$failure, "second step exited with 3")
    expect_identical(res$b, "SURVIVED")
    expect_true(cleaned)
})

test_that("mutant_status maps final results to mutant statuses", {
    expect_identical(mutant_status("SURVIVED"), "SURVIVED")
    expect_identical(mutant_status(job_result(TRUE)), "SURVIVED")
    expect_identical(mutant_status(job_result(FALSE, "failed")), "KILLED")
    expect_identical(mutant_status(job_result(FALSE, hang = "late")), "HANG")
})

test_that("supports_multicore follows the platform and the RStudio console", {
    skip_on_os("windows")
    old <- Sys.getenv(c("RSTUDIO", "RSTUDIO_TERM"), unset = NA)
    on.exit({
        for (v in names(old)) {
            if (is.na(old[[v]])) Sys.unsetenv(v) else do.call(Sys.setenv, as.list(old[v]))
        }
    }, add = TRUE)
    Sys.unsetenv(c("RSTUDIO", "RSTUDIO_TERM"))
    expect_true(supports_multicore())
    Sys.setenv(RSTUDIO = "1")
    expect_false(supports_multicore())
    Sys.setenv(RSTUDIO_TERM = "xterm")
    expect_true(supports_multicore())
})

test_that("extract_harness_test_args mirrors the testthat.R harness", {
  mk <- function(lines) {
    f <- tempfile(fileext = ".R")
    writeLines(lines, f)
    f
  }

  # Canonical harness with a filter: the filter is forwarded, package dropped.
  expect_equal(
    extract_harness_test_args(mk(c(
      "library(testthat)", "library(jsonlite)",
      "test_check(\"jsonlite\", filter = \"toJSON|fromJSON\")"
    ))),
    list(filter = "toJSON|fromJSON")
  )

  # Plain harness: nothing to forward (full suite runs).
  expect_equal(
    extract_harness_test_args(mk(c("library(testthat)", "test_check(\"pkg\")"))),
    list()
  )

  # `package` named, and a `reporter` argument is stripped.
  expect_equal(
    extract_harness_test_args(mk(
      "test_check(package = \"pkg\", reporter = \"summary\", filter = \"x\")"
    )),
    list(filter = "x")
  )

  # Namespaced call is recognised too.
  expect_equal(
    extract_harness_test_args(mk("testthat::test_check(\"pkg\", filter = \"y\")")),
    list(filter = "y")
  )

  # A non-literal argument cannot be evaluated from literals -> safe fallback
  # (empty list = run the full suite rather than guess).
  expect_equal(
    extract_harness_test_args(mk(c("flt <- \"a|b\"", "test_check(\"pkg\", filter = flt)"))),
    list()
  )

  # No harness file, or no test_check() call -> empty list.
  expect_equal(extract_harness_test_args(tempfile(fileext = ".R")), list())
  expect_equal(
    extract_harness_test_args(mk(c("library(tinytest)", "test_package(\"pkg\")"))),
    list()
  )
})

