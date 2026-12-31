untraced_lines <- function(...) {
  path <- tempfile(fileext = ".R")
  on.exit(unlink(path))
  writeLines(c(...), path)
  sort(vapply(untraced_function_ranges(path), function(r) r$first, integer(1)))
}

test_that("ordinary functions and covr-traced methods are not flagged", {
  expect_length(untraced_lines(
    "f <- function(x) x + 1",
    "g = function(x) lapply(x, function(y) f(y))",
    "\"h<-\" <- function(x, value) value",
    "limits <- c(1, 2)",
    "column <- limits_table[, 1]",
    "table <- f(1)",
    "setMethod(\"show\", \"cls\", function(object) f(object))",
    "Counter <- R6::R6Class(\"Counter\", public = list(add = function(n) n))",
    "Gen <- setRefClass(\"Gen\", methods = list(add = function(n) n))",
    "Gen$methods(sub = function(n) -n)"
  ), 0L)
})

test_that("functions kept in local(), lists, environments and closures are flagged", {
  expect_identical(untraced_lines(
    "fns <- local({",
    "  inner <- function(x) x",
    "  list(inner = inner)",
    "})",
    "tbl <- list(a = function(x) x)",
    "env$f <- function(x) x[, 1]",
    "v <- Vectorize(function(x) x)"
  ), c(1L, 5L, 6L, 7L))
})

test_that("a function stored elsewhere, or a factory called at load, is flagged", {
  expect_identical(untraced_lines(
    "stored <- function(x) x",
    "called <- function(x) x",
    "factory <- function() function(x) x",
    "unused_factory <- function() function(x) x",
    "tbl <- list(a = stored, b = called(1))",
    "made <- factory()"
  ), c(1L, 3L))
})

test_that("mutants of untraced functions run the full suite with an older covr", {
  skip_if_not_installed("covr")
  pkg_dir <- tempfile("untraced_")
  dir.create(file.path(pkg_dir, "R"), recursive = TRUE)
  on.exit(unlink(pkg_dir, recursive = TRUE))
  writeLines(c("f <- function(x) x", "tbl <- list(a = function(x) x)"),
             file.path(pkg_dir, "R", "a.R"))
  writeLines("g <- function(x) x", file.path(pkg_dir, "R", "b.R"))
  record <- function(line) list(first = line, last = line, tests = "t", ambiguous = FALSE)
  map <- list(by_file = list("a.R" = list(record(1L), record(2L))), durations = c(t = 1))

  expect_message(marked <- mark_untraced_functions(map, pkg_dir), "1 definition ")
  expect_identical(select_test_files(marked, "a.R", 1L, 1L), "t")
  expect_identical(select_test_files(marked, "a.R", 2L, 2L), "RUN_ALL")
  expect_identical(select_test_files(marked, "b.R", 1L, 1L), "UNCOVERED")
  expect_identical(marked$durations, map$durations)
})
