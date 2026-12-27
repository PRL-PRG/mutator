block_file_lines <- c(
  "library(stats)",
  "val <- 1",
  "test_that(\"a\", {",
  "  expect_true(TRUE)",
  "})",
  "testthat::test_that(\"b\", expect_true(TRUE))",
  "describe(\"c\", {",
  "  it(\"d\", expect_true(TRUE))",
  "})",
  "x <- 2; test_that(\"e\", expect_true(TRUE))",
  "for (k in 1:2) test_that(\"f\", expect_true(TRUE))"
)

write_block_test_dir <- function() {
  test_dir <- tempfile("blocks_")
  dir.create(test_dir)
  writeLines(block_file_lines, file.path(test_dir, "test-alpha.R"))
  writeLines("test_that(\"g\", expect_true(TRUE))", file.path(test_dir, "test_beta.R"))
  writeLines("test_that(", file.path(test_dir, "test-broken.R"))
  test_dir
}

test_that("parse_test_blocks finds the top-level test calls", {
  path <- tempfile(fileext = ".R")
  writeLines(block_file_lines, path)
  blocks <- parse_test_blocks(path)
  expect_identical(blocks$first, c(1L, 2L, 3L, 6L, 7L, 10L, 10L, 11L))
  expect_identical(blocks$is_test, c(FALSE, FALSE, TRUE, TRUE, TRUE, FALSE, TRUE, FALSE))

  writeLines("test_that(", path)
  expect_null(parse_test_blocks(path))
})

test_that("only lines starting a top-level test call are selectable", {
  path <- tempfile(fileext = ".R")
  writeLines(block_file_lines, path)
  blocks <- parse_test_blocks(path)
  expect_true(test_blocks_selectable(blocks, c(3L, 7L)))
  expect_false(test_blocks_selectable(blocks, 11L)) # inside a loop
  expect_false(test_blocks_selectable(blocks, 8L))  # nested it()
  expect_false(test_blocks_selectable(NULL, 3L))
})

test_that("reduce_test_file blanks the other test calls and keeps line numbers", {
  path <- tempfile(fileext = ".R")
  writeLines(block_file_lines, path)
  reduced <- reduce_test_file(parse_test_blocks(path), 6L)
  expected <- block_file_lines
  expected[c(3:5, 7:9)] <- ""
  # test "e" shares its line with other code, so it is kept.
  expect_identical(reduced, expected)
})

test_that("select_test_blocks reduces only files selected by block", {
  test_dir <- write_block_test_dir()
  parsed <- new.env()
  names_by_token <- test_file_names_by_token(test_dir)
  select <- function(tokens, file_tokens) {
    select_test_blocks(tokens, file_tokens, test_dir, names_by_token, parsed)
  }
  expect_identical(
    select(c("alpha@6", "alpha@3", "beta@1"), c("alpha", "beta")),
    list("test-alpha.R" = c(3L, 6L), "test_beta.R" = 1L)
  )
  # Code outside the blocks covers the mutant: the whole file runs.
  expect_identical(select(c("alpha@3", "alpha"), "alpha"), list())
  expect_identical(select("alpha@11", "alpha"), list())
  expect_identical(select("broken@1", "broken"), list())
  expect_identical(select("missing@1", "missing"), list())
  expect_setequal(ls(parsed), c("test-alpha.R", "test_beta.R", "test-broken.R"))
})

test_that("write_test_files replaces links without touching the source", {
  test_dir <- write_block_test_dir()
  pkg_copy <- tempfile("copy_")
  dir.create(file.path(pkg_copy, "tests", "testthat"), recursive = TRUE)
  copy_file <- file.path(pkg_copy, "tests", "testthat", "test-alpha.R")
  link_or_copy(file.path(test_dir, "test-alpha.R"), copy_file)

  write_test_files(pkg_copy, reduced_test_lines(pkg_copy, list("test-alpha.R" = 3L)))

  expect_identical(readLines(file.path(test_dir, "test-alpha.R")), block_file_lines)
  expect_identical(Sys.readlink(copy_file), "")
  expected <- block_file_lines
  expected[c(6L, 7:9)] <- ""
  expect_identical(readLines(copy_file), expected)
})

test_that("build_mutant_test_plan records the blocks to run", {
  pkg_dir <- tempfile("blockplan_")
  dir.create(file.path(pkg_dir, "tests"), recursive = TRUE)
  file.rename(write_block_test_dir(), file.path(pkg_dir, "tests", "testthat"))
  cov_map <- list(by_file = list("calc.R" = list(
    list(first = 1L, last = 1L, tests = c("alpha@3", "beta"), ambiguous = FALSE)
  )))
  mutants <- list(m = list(loc = list(file_path = "R/calc.R", start_line = 1L, end_line = 1L)))
  plan <- build_mutant_test_plan(mutants, TRUE, cov_map, pkg_dir, list())
  expect_identical(plan$m$test_filter, coverage_filter_regex(c("alpha", "beta")))
  expect_identical(plan$m$test_blocks, list("test-alpha.R" = 3L))
})

test_that("prioritize_tests runs the cheapest tests first", {
  names_by_token <- list(alpha = "test-alpha.R", beta = "test_beta.R")
  blocks <- list("test-alpha.R" = c(3L, 6L))

  single <- prioritize_tests(c("alpha", "beta"), blocks, names_by_token, NULL)
  expect_identical(single$stages, list(list(tokens = c("alpha", "beta"), test_blocks = blocks)))
  expect_identical(single$cost, NA_real_)

  durations <- c("alpha@3" = 0.1, "alpha@6" = 5, alpha = 0.2, "beta@1" = 0.3, beta = 0.05)
  res <- prioritize_tests(c("alpha", "beta"), blocks, names_by_token, durations)
  expect_identical(res$stages[[1]], list(tokens = c("alpha", "beta"), test_blocks = list("test-alpha.R" = 3L)))
  expect_identical(res$stages[[2]], list(tokens = "alpha", test_blocks = list("test-alpha.R" = 6L)))
  expect_equal(res$cost, 5.45)

  # No test fits in the first stage's share: a single stage.
  even <- prioritize_tests("alpha", blocks, names_by_token, c("alpha@3" = 1, "alpha@6" = 1))
  expect_length(even$stages, 1L)

  # Tests without a recorded duration run in the second stage.
  unknown <- prioritize_tests(c("alpha", "beta"), blocks, names_by_token, c("alpha@3" = 0.1))
  expect_identical(unknown$stages[[1]], list(tokens = "beta", test_blocks = list()))
  expect_identical(unknown$stages[[2]], list(tokens = "alpha", test_blocks = list("test-alpha.R" = c(3L, 6L))))
  expect_identical(unknown$cost, Inf)
})

test_that("build_mutant_test_plan splits the tests into stages with durations", {
  pkg_dir <- tempfile("blockplan_")
  dir.create(file.path(pkg_dir, "tests"), recursive = TRUE)
  file.rename(write_block_test_dir(), file.path(pkg_dir, "tests", "testthat"))
  cov_map <- list(
    by_file = list("calc.R" = list(
      list(first = 1L, last = 1L, tests = c("alpha@3", "alpha@6", "beta@1"), ambiguous = FALSE),
      list(first = 5L, last = 5L, tests = "alpha", ambiguous = TRUE)
    )),
    durations = c("alpha@3" = 4, "alpha@6" = 0.1, "beta@1" = 6)
  )
  mutants <- list(
    m = list(loc = list(file_path = "R/calc.R", start_line = 1L, end_line = 1L)),
    all = list(loc = list(file_path = "R/calc.R", start_line = 5L, end_line = 5L))
  )
  plan <- build_mutant_test_plan(mutants, TRUE, cov_map, pkg_dir, list())
  expect_identical(plan$m$test_filter, coverage_filter_regex("alpha"))
  expect_identical(plan$m$test_blocks, list("test-alpha.R" = 6L))
  expect_identical(plan$m$next_stage, list(
    test_filter = coverage_filter_regex(c("alpha", "beta")),
    test_blocks = list("test-alpha.R" = 3L, "test_beta.R" = 1L)
  ))
  expect_equal(plan$m$cost, 10.1)
  expect_equal(plan$m$share, 1)
  expect_identical(plan$all$cost, Inf)
  expect_null(plan$all$share)
})

test_that("start_mutant_job reduces the files of both stages from the original", {
  test_dir <- write_block_test_dir()
  pkg_copy <- tempfile("copy_")
  dir.create(file.path(pkg_copy, "tests"), recursive = TRUE)
  file.rename(test_dir, file.path(pkg_copy, "tests", "testthat"))
  seen <- NULL
  testthat::local_mocked_bindings(
    start_package_tests = function(context, pkg_path, timeout_seconds, test_filter, next_stage) {
      seen <<- list(test_filter = test_filter, next_stage = next_stage)
      job_result(TRUE)
    }
  )
  plan <- list(m = list(
    action = "run", test_filter = "first", test_blocks = list("test-alpha.R" = 3L),
    next_stage = list(test_filter = "second", test_blocks = list("test-alpha.R" = 6L))
  ))
  start_mutant_job("m", list(m = pkg_copy), plan, list(), 5)

  stage_one <- block_file_lines
  stage_one[c(6L, 7:9)] <- ""
  stage_two <- block_file_lines
  stage_two[c(3:5, 7:9)] <- ""
  expect_identical(readLines(file.path(pkg_copy, "tests", "testthat", "test-alpha.R")), stage_one)
  expect_identical(seen$test_filter, "first")
  expect_identical(seen$next_stage, list(test_filter = "second", files = list("test-alpha.R" = stage_two)))
})

test_that("execute_package_mutants starts the most expensive mutants first", {
  started <- NULL
  testthat::local_mocked_bindings(
    run_mutant_jobs = function(ids, start_one, workers) {
      started <<- ids
      as.list(paste0("result-", ids))
    }
  )
  mutants <- list(a = list(pkg = "a"), b = list(pkg = "b"), c = list(pkg = "c"), d = list(pkg = "d"))
  plan <- list(
    a = list(action = "run", cost = 1),
    b = list(action = "run", cost = Inf),
    c = list(action = "survived"),
    d = list(action = "run", cost = 3)
  )
  res <- suppressMessages(execute_package_mutants(mutants, plan, list(), 5, 1))
  expect_identical(started, c("b", "d", "a", "c"))
  expect_identical(res$results, list(a = "result-a", b = "result-b", c = "result-c", d = "result-d"))
})

test_that("execute_package_mutants gives each mutant its own timeout", {
  timeouts <- list()
  testthat::local_mocked_bindings(
    run_mutant_jobs = function(ids, start_one, workers) lapply(ids, start_one),
    start_mutant_job = function(id, pkg_dir_list, test_plan, test_context, timeout_seconds) {
      timeouts[[id]] <<- timeout_seconds
      "SURVIVED"
    }
  )
  mutants <- list(a = list(pkg = "a"), b = list(pkg = "b"), c = list(pkg = "c"))
  plan <- list(
    a = list(action = "run", cost = 1, share = 0.1),
    b = list(action = "run", cost = Inf),
    c = list(action = "run", cost = 9, share = 0.9)
  )
  scale <- list(contended = 100, floor = 15)
  suppressMessages(execute_package_mutants(mutants, plan, list(), 150, 1, scale))
  expect_equal(timeouts[c("a", "b", "c")], list(a = 45, b = 150, c = 150))

  timeouts <- list()
  suppressMessages(execute_package_mutants(mutants, plan, list(), 150, 1))
  expect_equal(unlist(timeouts), c(b = 150, c = 150, a = 150))
})

test_that("a testthat run reports the time spent in tests", {
  skip_on_cran()
  skip_if_not_installed("pkgload")
  pkg <- tempfile("timedpkg_")
  dir.create(file.path(pkg, "R"), recursive = TRUE)
  dir.create(file.path(pkg, "tests", "testthat"), recursive = TRUE)
  writeLines(c("Package: timedpkg", "Version: 0.0.1", "Title: T", "Description: T.",
    "License: MIT", "Encoding: UTF-8"), file.path(pkg, "DESCRIPTION"))
  writeLines("f <- function() 1", file.path(pkg, "R", "f.R"))
  writeLines(c(
    "test_that('slow', { Sys.sleep(0.5); expect_equal(f(), 1) })",
    "test_that('fast', expect_equal(f(), 1))"
  ), file.path(pkg, "tests", "testthat", "test-f.R"))

  result <- run_job_sync(start_testthat_tests(
    pkg, timeout_seconds = 60, harness_args = list(), cran = FALSE,
    fail_fast = FALSE, full_log = FALSE
  ))
  expect_true(result$passed)
  expect_gte(result$test_seconds, 0.5)
  expect_lt(result$test_seconds, result$elapsed)

  staged <- run_job_sync(start_testthat_tests(
    pkg, timeout_seconds = 60, harness_args = list(), cran = FALSE,
    fail_fast = FALSE, full_log = FALSE,
    next_stage = list(test_filter = NULL, files = list())
  ))
  expect_gte(staged$test_seconds, 1)
})
