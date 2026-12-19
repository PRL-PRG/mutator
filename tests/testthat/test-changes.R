ranges <- function(file, start, end) {
  data.frame(file = file, start = as.integer(start), end = as.integer(end),
    stringsAsFactors = FALSE)
}

test_that("parse_unified_diff keeps the added and modified lines of a git diff", {
  patch <- c(
    "diff --git a/R/a.R b/R/a.R",
    "index 1111111..2222222 100644",
    "--- a/R/a.R",
    "+++ b/R/a.R",
    "@@ -2,4 +2,5 @@ f <- function(x) {",
    "   y <- 1",
    "-  x + y",
    "+  z <- 2",
    "+  x + y + z",
    "   # context",
    " }",
    "@@ -20 +21,0 @@",
    "-gone <- TRUE",
    "@@ -30,0 +31 @@",
    "+added <- TRUE",
    "diff --git a/R/b.R b/R/b.R",
    "--- a/R/b.R",
    "+++ b/R/b.R",
    "@@ -1 +1 @@",
    "-b <- 1",
    "+b <- 2"
  )
  expect_identical(
    parse_unified_diff(patch),
    ranges(c("R/a.R", "R/a.R", "R/b.R"), c(3, 31, 1), c(4, 31, 1))
  )
})

test_that("parse_unified_diff handles new, deleted, and renamed files", {
  patch <- c(
    "diff --git a/R/new.R b/R/new.R",
    "new file mode 100644",
    "--- /dev/null",
    "+++ b/R/new.R",
    "@@ -0,0 +1,2 @@",
    "+new <- function() 1",
    "+other <- 2",
    "diff --git a/R/old.R b/R/old.R",
    "deleted file mode 100644",
    "--- a/R/old.R",
    "+++ /dev/null",
    "@@ -1 +0,0 @@",
    "-old <- 1",
    "diff --git a/R/from.R b/R/to.R",
    "similarity index 80%",
    "rename from R/from.R",
    "rename to R/to.R",
    "--- a/R/from.R",
    "+++ b/R/to.R",
    "@@ -1 +1 @@",
    "-x <- 1",
    "+x <- 2",
    "diff --git a/data.bin b/data.bin",
    "Binary files a/data.bin and b/data.bin differ"
  )
  expect_identical(
    parse_unified_diff(patch),
    ranges(c("R/new.R", "R/to.R"), c(1, 1), c(2, 1))
  )
})

test_that("hunk bodies are delimited by their line counts", {
  # The removed line "-- not a header" reads as "--- not a header".
  patch <- c(
    "--- a/R/a.R",
    "+++ b/R/a.R",
    "@@ -1,2 +1,2 @@",
    "--- not a header",
    "+x <- 1",
    "\\ No newline at end of file",
    " y <- 2"
  )
  expect_identical(parse_unified_diff(patch), ranges("R/a.R", 1, 1))
})

test_that("parse_unified_diff reads diff -u output and git's quoted paths", {
  plain <- c(
    "--- old/R/a.R\t2026-01-01 10:00:00.000000000 +0100",
    "+++ new/R/a.R\t2026-01-02 10:00:00.000000000 +0100",
    "@@ -1 +1 @@",
    "-a <- 1",
    "+a <- 2"
  )
  expect_identical(parse_unified_diff(plain), ranges("new/R/a.R", 1, 1))

  quoted <- c(
    "--- \"a/R/caf\\303\\251.R\"",
    "+++ \"b/R/caf\\303\\251.R\"",
    "@@ -1 +1 @@",
    "-a <- 1",
    "+a <- 2"
  )
  expect_identical(parse_unified_diff(quoted)$file, "R/caf\u00e9.R")
})

test_that("a quoted path is never evaluated", {
  flag <- tempfile()
  patch <- c(
    "--- a/R/a.R",
    sprintf("+++ \"b/x\"; file.create(\"%s\"); \"y\"", flag),
    "@@ -1 +1 @@",
    "-a <- 1",
    "+a <- 2"
  )
  parse_unified_diff(patch)
  expect_false(file.exists(flag))
})

test_that("diff_changes reads a file or text and resolves paths against root", {
  root <- tempfile("repo_")
  patch <- "--- a/R/a.R\r\n+++ b/R/a.R\r\n@@ -1 +1,2 @@\r\n a <- 1\r\n+b <- 2\r\n"
  from_text <- diff_changes(patch, root = root)
  expect_identical(from_text$file, normalizePath(file.path(root, "R/a.R"), mustWork = FALSE))
  expect_identical(c(from_text$start, from_text$end), c(2L, 2L))

  patch_file <- tempfile(fileext = ".diff")
  writeLines(strsplit(patch, "\r\n")[[1]], patch_file)
  expect_identical(diff_changes(patch_file, root = root), from_text)

  expect_identical(nrow(diff_changes("diff --git a/x b/x", root = root)), 0L)
})

test_that("normalize_changes validates and resolves relative paths", {
  base <- tempfile("pkg_")
  out <- normalize_changes(data.frame(file = "R/a.R", start = 2, end = 3), base)
  expect_identical(out$file, normalizePath(file.path(base, "R/a.R"), mustWork = FALSE))
  expect_identical(c(out$start, out$end), c(2L, 3L))
  expect_null(normalize_changes(NULL, base))

  expect_error(normalize_changes(list(file = "a"), base), "data frame")
  expect_error(normalize_changes(data.frame(file = "a", start = 3, end = 2), base), "start <= end")
  expect_error(normalize_changes(data.frame(file = "a", start = 0, end = 2), base), "start <= end")
})

test_that("mutate_file keeps only the mutants on changed lines", {
  src <- tempfile(fileext = ".R")
  writeLines(c(
    "f <- function(x, y) {",
    "  a <- x + y",
    "  if (a > 10) a * 2 else a - 1",
    "}"
  ), src)
  changes <- data.frame(file = src, start = 2, end = 2)

  mutants <- suppressMessages(mutate_file(src, tempfile("mut_"),
    max_line_deletions = 5, changes = changes))
  lines <- vapply(mutants, function(m) c(m$loc$start_line, m$loc$end_line), integer(2))
  expect_gt(length(mutants), 0)
  expect_true(all(lines == 2L))
  expect_true("line_delete" %in% vapply(mutants, function(m) m$loc$operator_id, ""))

  unchanged <- data.frame(file = tempfile(fileext = ".R"), start = 1, end = 1)
  expect_identical(mutate_file(src, tempfile("mut_"), changes = unchanged), list())
})

test_that("mutate_package only mutates the changed files and lines", {
  temp_dir <- tempfile()
  dir.create(temp_dir)
  on.exit(unlink(temp_dir, recursive = TRUE))

  pkg_dir <- make_exclusion_pkg(temp_dir, "changesPkg",
    r_files = list(
      "a.R" = c("a <- function(x) {", "  y <- x + 1", "  y * 2", "}"),
      "b.R" = "b <- function(x) x - 1"
    ),
    test_files = list("test-a.R" = "test_that('a', expect_equal(a(1), 4))"))

  local_mocked_bindings(
    run_package_baseline = function(...) list(elapsed = 1, coverage_map = NULL),
    run_mutant_jobs = function(ids, start_one, workers) lapply(ids, function(...) TRUE)
  )

  expect_message(
    result <- mutate_package(pkg_dir, cores = 1, coverage_guided = FALSE,
      changes = data.frame(file = "R/a.R", start = 3, end = 3)),
    "1 of 2 R file\\(s\\) have changes"
  )
  locs <- lapply(result$package_mutants, function(m) m$mutation_loc)
  expect_gt(length(locs), 0)
  expect_true(all(vapply(locs, function(l) basename(l$file_path) == "a.R", logical(1))))
  expect_true(all(vapply(locs, function(l) l$start_line == 3L, logical(1))))

  expect_message(
    none <- mutate_package(pkg_dir, cores = 1, coverage_guided = FALSE,
      changes = data.frame(file = "tests/testthat/test-a.R", start = 1, end = 1)),
    "0 of 2 R file\\(s\\) have changes"
  )
  expect_length(none$package_mutants, 0)
})
