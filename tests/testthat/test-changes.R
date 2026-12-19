ranges <- function(file, start, end, deleted = FALSE) {
  data.frame(file = file, start = as.integer(start), end = as.integer(end),
    deleted = rep_len(deleted, length(file)), stringsAsFactors = FALSE)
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
  # The removal at old line 20 is a pure deletion after new line 21; the other
  # removals are replaced by added lines.
  expect_identical(
    parse_unified_diff(patch),
    ranges(c("R/a.R", "R/a.R", "R/b.R", "R/a.R"), c(3, 31, 1, 21), c(4, 31, 1, 21),
      deleted = c(FALSE, FALSE, FALSE, TRUE))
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

  expect_identical(result$changes$file,
    normalizePath(file.path(pkg_dir, "R", "a.R"), mustWork = FALSE))
})

test_that("mutate_package stops before the baseline when no R file changed", {
  temp_dir <- tempfile()
  dir.create(temp_dir)
  on.exit(unlink(temp_dir, recursive = TRUE))
  pkg_dir <- make_exclusion_pkg(temp_dir, "noChangesPkg",
    r_files = list("a.R" = "a <- function(x) x + 1"),
    test_files = list("test-a.R" = "test_that('a', expect_equal(a(1), 2))"))

  local_mocked_bindings(run_package_baseline = function(...) stop("should not run"))
  expect_message(
    none <- mutate_package(pkg_dir, cores = 1,
      changes = data.frame(file = "tests/testthat/test-a.R", start = 1, end = 1)),
    "nothing to mutate"
  )
  expect_length(none$package_mutants, 0)
  expect_identical(none$summary$tested, 0L)
  expect_identical(none$summary$mutation_score, NA_real_)
  expect_s3_class(none$changes, "data.frame")
})

test_that("the summary reports the scope and a missing score", {
  summary <- list(mutation_score = NA_real_, mutation_score_ci = NULL)
  expect_match(format_mutation_score_line(summary), "none \\(no mutant tested\\)")

  result <- build_package_mutation_result(list(), list(), list(), 0L, 0.95,
    timing = list(baseline = 0, generation = 0, test_execution = 0,
      equivalence_detection = 0))
  result$changes <- data.frame(file = "a.R", start = 1L, end = 1L)
  expect_message(report_package_mutation_result(result, pkg_dir = "."),
    "Scope: +changed lines only")
})

# A throwaway git repository with a commit of `files` (named list of lines).
make_git_repo <- function(files) {
  repo <- tempfile("repo_")
  dir.create(repo)
  git(repo, "init", "-q", "-b", "main")
  write_files(repo, files)
  git(repo, "add", "-A")
  git(repo, "commit", "-q", "-m", "init")
  normalizePath(repo)
}

git <- function(repo, ...) {
  res <- processx::run("git", c(
    "-c", "user.name=t", "-c", "user.email=t@example.com", "-c", "commit.gpgsign=false",
    ...
  ), wd = repo, error_on_status = FALSE)
  if (res$status != 0L) stop(res$stderr)
  invisible(res$stdout)
}

write_files <- function(repo, files) {
  for (name in names(files)) {
    dir.create(dirname(file.path(repo, name)), recursive = TRUE, showWarnings = FALSE)
    writeLines(files[[name]], file.path(repo, name))
  }
}

as_ranges <- function(changes, repo) {
  changes$file <- substring(changes$file, nchar(repo) + 2L)
  changes[order(changes$file, changes$start), , drop = FALSE]
}

test_that("git_changes compares HEAD with the working tree, untracked files included", {
  skip_if(Sys.which("git") == "")
  repo <- make_git_repo(list("R/a.R" = c("a <- 1", "b <- 2", "c <- 3"), "R/b.R" = "x <- 1"))
  on.exit(unlink(repo, recursive = TRUE, force = TRUE), add = TRUE)
  write_files(repo, list(
    "R/a.R" = c("a <- 1", "b <- 20", "c <- 3", "d <- 4"),
    "R/new.R" = c("n <- 1", "m <- 2"),
    "notes.txt" = "not R"
  ))
  git(repo, "add", "R/a.R")
  write_files(repo, list("R/b.R" = "x <- 10"))

  changes <- git_changes(dir = file.path(repo, "R"))
  expect_identical(
    as_ranges(changes, repo),
    ranges(c("R/a.R", "R/a.R", "R/b.R", "R/new.R"), c(2, 4, 1, 1), c(2, 4, 1, 2)),
    ignore_attr = TRUE
  )
})

test_that("git_changes compares two commits when the working tree is at `to`", {
  skip_if(Sys.which("git") == "")
  repo <- make_git_repo(list("R/a.R" = c("a <- 1", "b <- 2")))
  on.exit(unlink(repo, recursive = TRUE, force = TRUE), add = TRUE)
  write_files(repo, list("R/a.R" = c("a <- 1", "b <- 3")))
  git(repo, "commit", "-q", "-am", "second")
  write_files(repo, list("R/a.R" = c("a <- 0", "b <- 3")))
  git(repo, "commit", "-q", "-am", "third")

  expect_identical(
    as_ranges(git_changes(from = "HEAD~2", to = "HEAD", dir = repo), repo),
    ranges("R/a.R", 1, 2), ignore_attr = TRUE
  )
  expect_error(
    git_changes(from = "HEAD~2", to = "HEAD~1", dir = repo),
    "working tree differs from HEAD~1"
  )
  write_files(repo, list("R/a.R" = c("a <- 0", "b <- 3", "dirty <- TRUE")))
  expect_error(git_changes(from = "HEAD~1", to = "HEAD", dir = repo), "differs from HEAD")
})

test_that("git_changes(since =) gives the changes of the branch since it forked", {
  skip_if(Sys.which("git") == "")
  repo <- make_git_repo(list("R/a.R" = c("a <- 1", "b <- 2", "c <- 3")))
  on.exit(unlink(repo, recursive = TRUE, force = TRUE), add = TRUE)
  git(repo, "checkout", "-q", "-b", "feature")
  write_files(repo, list("R/a.R" = c("a <- 1", "b <- 20", "c <- 3")))
  git(repo, "commit", "-q", "-am", "feature")
  git(repo, "checkout", "-q", "main")
  write_files(repo, list("R/main.R" = "m <- 1"))
  git(repo, "add", "-A")
  git(repo, "commit", "-q", "-m", "main moves on")
  git(repo, "checkout", "-q", "feature")

  expect_identical(
    as_ranges(git_changes(since = "main", dir = repo), repo),
    ranges("R/a.R", 2, 2), ignore_attr = TRUE
  )
  expect_error(git_changes(from = "HEAD", since = "main", dir = repo), "either")
  expect_error(git_changes(since = "main", to = "HEAD", dir = repo), "leave `to` NULL")
})

test_that("git_changes(staged = TRUE) needs the staged files to match the working tree", {
  skip_if(Sys.which("git") == "")
  repo <- make_git_repo(list("R/a.R" = c("a <- 1", "b <- 2")))
  on.exit(unlink(repo, recursive = TRUE, force = TRUE), add = TRUE)
  write_files(repo, list("R/a.R" = c("a <- 1", "b <- 3"), "R/new.R" = "n <- 1"))
  git(repo, "add", "R/a.R")
  expect_identical(
    as_ranges(git_changes(staged = TRUE, dir = repo), repo),
    ranges("R/a.R", 2, 2), ignore_attr = TRUE
  )
  write_files(repo, list("R/a.R" = c("a <- 0", "b <- 3")))
  expect_error(git_changes(staged = TRUE, dir = repo), "unstaged changes")
})

test_that("git_changes ignores whitespace on request and reports git errors", {
  skip_if(Sys.which("git") == "")
  repo <- make_git_repo(list("R/a.R" = c("f <- function(x) {", "  x + 1", "}")))
  on.exit(unlink(repo, recursive = TRUE, force = TRUE), add = TRUE)
  write_files(repo, list("R/a.R" = c("f <- function(x) {", "    x + 1", "}")))
  expect_identical(nrow(git_changes(dir = repo)), 1L)
  expect_identical(nrow(git_changes(ignore_whitespace = TRUE, dir = repo)), 0L)

  expect_error(git_changes(from = "no-such-ref", dir = repo), "git diff failed")
  expect_error(git_changes(dir = tempdir()), "git rev-parse failed")
})

test_that("mutate_package uses git changes for a package in a repository subfolder", {
  skip_if(Sys.which("git") == "")
  repo <- make_git_repo(list(
    "pkg/DESCRIPTION" = c("Package: subPkg", "Version: 0.1.0", "Title: T",
      "Description: T.", "Author: A", "License: MIT"),
    "pkg/NAMESPACE" = "exportPattern(\"^[[:alpha:]]+\")",
    "pkg/R/a.R" = c("a <- function(x) {", "  y <- x + 1", "  y * 2", "}"),
    "pkg/R/b.R" = "b <- function(x) x - 1",
    "pkg/tests/testthat/test-a.R" = "test_that('a', expect_equal(a(1), 4))"
  ))
  on.exit(unlink(repo, recursive = TRUE, force = TRUE), add = TRUE)
  write_files(repo, list("pkg/R/a.R" = c("a <- function(x) {", "  y <- x + 1", "  y * 3", "}")))

  local_mocked_bindings(
    run_package_baseline = function(...) list(elapsed = 1, coverage_map = NULL),
    run_mutant_jobs = function(ids, start_one, workers) lapply(ids, function(...) TRUE)
  )
  pkg <- file.path(repo, "pkg")
  result <- suppressMessages(mutate_package(pkg, cores = 1, coverage_guided = FALSE,
    changes = git_changes(dir = pkg)))
  locs <- lapply(result$package_mutants, function(m) m$mutation_loc)
  expect_gt(length(locs), 0)
  expect_true(all(vapply(locs, function(l) basename(l$file_path) == "a.R" && l$start_line == 3L,
    logical(1))))
})

test_that("git_changes does not depend on the user's diff settings", {
  skip_if(Sys.which("git") == "")
  repo <- make_git_repo(list("R/a.R" = c("a <- 1", "b <- 2")))
  on.exit(unlink(repo, recursive = TRUE, force = TRUE), add = TRUE)
  for (setting in list(c("diff.noprefix", "true"), c("diff.mnemonicPrefix", "true"),
    c("color.ui", "always"), c("diff.relative", "true"))) {
    git(repo, "config", setting[1], setting[2])
  }
  write_files(repo, list("R/a.R" = c("a <- 1", "b <- 3")))
  expect_identical(
    as_ranges(git_changes(dir = file.path(repo, "R")), repo),
    ranges("R/a.R", 2, 2), ignore_attr = TRUE
  )
})

test_that("pure deletions are recorded as the line before the gap", {
  context_diff <- c(
    "--- a/R/a.R", "+++ b/R/a.R",
    "@@ -1,4 +1,3 @@",
    " a <- 1",
    "-b <- 2",
    " c <- 3",
    " d <- 4"
  )
  expect_identical(parse_unified_diff(context_diff), ranges("R/a.R", 1, 1, deleted = TRUE))

  at_top <- c("--- a/R/a.R", "+++ b/R/a.R", "@@ -1 +0,0 @@", "-a <- 1")
  expect_identical(nrow(parse_unified_diff(at_top)), 0L)

  expect_identical(
    normalize_changes(data.frame(file = "a.R", start = 1, end = 1), "/x")$deleted,
    FALSE
  )
})

source_lines <- c(
  "f <- function(x) {",  # 1
  "  y <- x + 1",        # 2
  "  y * 2",             # 3
  "}",                   # 4
  "g <- function(x) {",  # 5
  "  x - 1",             # 6
  "}"                    # 7
)

test_that("lines_in_scope extends changes to the functions they touch", {
  parsed <- parse(text = source_lines, keep.source = TRUE)
  rows <- function(start, deleted = FALSE) {
    data.frame(file = "a.R", start = start, end = start, deleted = deleted)
  }
  expect_identical(lines_in_scope(rows(3), parsed, "lines"), 3L)
  expect_setequal(lines_in_scope(rows(3), parsed, "functions"), 1:4)
  # Lines removed inside g (after line 5) touch g ...
  expect_setequal(lines_in_scope(rows(5, TRUE), parsed, "functions"), 5:7)
  # ... but a whole function removed between f and g touches neither.
  expect_length(lines_in_scope(rows(4, TRUE), parsed, "functions"), 0)
})

test_that("line deletion keeps to a single changed line", {
  src <- tempfile(fileext = ".R")
  writeLines(source_lines, src)
  deleted <- unlist(lapply(1:20, function(seed) {
    set.seed(seed)
    m <- delete_line_mutants(src, tempdir(), only_lines = 3L)
    vapply(m, function(x) x$info$deleted_line, integer(1))
  }))
  expect_true(all(deleted == 3L))
})

test_that("mutate_file keeps whole functions with changes_scope = \"functions\"", {
  src <- tempfile(fileext = ".R")
  writeLines(source_lines, src)
  span <- function(mutants) {
    range(unlist(lapply(mutants, function(m) c(m$loc$start_line, m$loc$end_line))))
  }

  in_f <- data.frame(file = src, start = 3, end = 3)
  lines <- suppressMessages(mutate_file(src, tempfile("mut_"), changes = in_f))
  functions <- suppressMessages(mutate_file(src, tempfile("mut_"), changes = in_f,
    changes_scope = "functions"))
  expect_identical(span(lines), c(3L, 3L))
  expect_gt(length(functions), length(lines))
  expect_true(all(span(functions) >= 1L & span(functions) <= 4L))

  in_g <- data.frame(file = src, start = 5, end = 5, deleted = TRUE)
  expect_length(mutate_file(src, tempfile("mut_"), changes = in_g), 0)
  removed <- suppressMessages(mutate_file(src, tempfile("mut_"), changes = in_g,
    changes_scope = "functions"))
  expect_gt(length(removed), 0)
  expect_true(all(span(removed) >= 5L))
})

test_that("mutate_package uses a deletion inside a function in the functions scope", {
  skip_if(Sys.which("git") == "")
  repo <- make_git_repo(list(
    "DESCRIPTION" = c("Package: delPkg", "Version: 0.1.0", "Title: T",
      "Description: T.", "Author: A", "License: MIT"),
    "NAMESPACE" = "exportPattern(\"^[[:alpha:]]+\")",
    "R/a.R" = source_lines,
    "tests/testthat/test-a.R" = "test_that('f', expect_equal(f(1), 4))"
  ))
  on.exit(unlink(repo, recursive = TRUE, force = TRUE), add = TRUE)
  write_files(repo, list("R/a.R" = source_lines[-2]))

  local_mocked_bindings(
    run_package_baseline = function(...) list(elapsed = 1, coverage_map = NULL),
    run_mutant_jobs = function(ids, start_one, workers) lapply(ids, function(...) TRUE)
  )
  changes <- git_changes(dir = repo)
  expect_identical(as_ranges(changes, repo), ranges("R/a.R", 1, 1, deleted = TRUE),
    ignore_attr = TRUE)

  expect_message(
    mutate_package(repo, cores = 1, coverage_guided = FALSE, changes = changes),
    "nothing to mutate"
  )
  expect_message(
    result <- mutate_package(repo, cores = 1, coverage_guided = FALSE, changes = changes,
      changes_scope = "functions"),
    "Scope: +functions with changes only"
  )
  expect_identical(result$changes_scope, "functions")
  starts <- vapply(result$package_mutants, function(m) m$mutation_loc$start_line, integer(1))
  expect_gt(length(starts), 0)
  expect_true(all(starts <= 3L))
})
