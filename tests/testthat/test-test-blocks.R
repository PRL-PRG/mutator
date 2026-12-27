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
  expect_identical(
    select_test_blocks(c("alpha@6", "alpha@3", "beta@1"), c("alpha", "beta"), test_dir, parsed),
    list("test-alpha.R" = c(3L, 6L), "test_beta.R" = 1L)
  )
  # Code outside the blocks covers the mutant: the whole file runs.
  expect_identical(select_test_blocks(c("alpha@3", "alpha"), "alpha", test_dir, parsed), list())
  expect_identical(select_test_blocks("alpha@11", "alpha", test_dir, parsed), list())
  expect_identical(select_test_blocks("broken@1", "broken", test_dir, parsed), list())
  expect_identical(select_test_blocks("missing@1", "missing", test_dir, parsed), list())
  expect_setequal(ls(parsed), c("test-alpha.R", "test_beta.R", "test-broken.R"))
})

test_that("write_reduced_test_files replaces links without touching the source", {
  test_dir <- write_block_test_dir()
  pkg_copy <- tempfile("copy_")
  dir.create(file.path(pkg_copy, "tests", "testthat"), recursive = TRUE)
  copy_file <- file.path(pkg_copy, "tests", "testthat", "test-alpha.R")
  link_or_copy(file.path(test_dir, "test-alpha.R"), copy_file)

  write_reduced_test_files(pkg_copy, list("test-alpha.R" = 3L))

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
