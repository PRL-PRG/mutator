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
        map_mutants = function(ids, fun, workers) lapply(ids, function(...) list()),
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

test_that("map_mutants runs in this session or on a PSOCK cluster", {
    # A function that does not refer to mutator, so cluster workers need not
    # load it.
    fun <- function(id) paste0(id, ":", Sys.getpid())
    environment(fun) <- globalenv()
    ids <- c("a", "b", "c")

    seq_res <- map_mutants(ids, fun, workers = 1)
    expect_identical(unlist(seq_res), paste0(ids, ":", Sys.getpid()))

    testthat::local_mocked_bindings(supports_multicore = function() FALSE)
    cl_res <- unlist(map_mutants(ids, fun, workers = 2))
    expect_identical(sub(":.*", "", cl_res), ids)
    # Ran in worker processes, not here.
    expect_false(any(endsWith(cl_res, paste0(":", Sys.getpid()))))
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

