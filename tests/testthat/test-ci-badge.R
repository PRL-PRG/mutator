test_that("CI badge message shows the score", {
  ci <- new.env(parent = globalenv())
  sys.source(system.file("ci", "mutation-score.R", package = "mutator"), envir = ci)

  expect_equal(ci$format_badge_message(83.25), "83.2%")
})

test_that("CI badge message includes confidence interval when available", {
  ci <- new.env(parent = globalenv())
  sys.source(system.file("ci", "mutation-score.R", package = "mutator"), envir = ci)

  expect_equal(
    ci$format_badge_message(83.25, c(78.1, 87.9), 0.95),
    "83.2% -5.2/+4.7% (95% CI)"
  )
})

test_that("CI badge message can hide an available confidence interval", {
  ci <- new.env(parent = globalenv())
  sys.source(system.file("ci", "mutation-score.R", package = "mutator"), envir = ci)

  expect_equal(
    ci$format_badge_message(83.25, c(78.1, 87.9), 0.95, show_ci = FALSE),
    "83.2%"
  )
})

ci_env <- function() {
  ci <- new.env(parent = globalenv())
  sys.source(system.file("ci", "mutation-score.R", package = "mutator"), envir = ci)
  ci
}

test_that("CI changes: pr uses the pull request's base, other refs as they are", {
  ci <- ci_env()
  expect_identical(ci$changes_since("pr", "main"), "origin/main")
  expect_message(expect_null(ci$changes_since("pr", NULL)), "whole package")
  expect_identical(ci$changes_since("HEAD~1", NULL), "HEAD~1")
  expect_null(ci$changes_since(NULL, "main"))
})

# A pull request on a small package: origin/main is the base, the branch
# commits `files`.
ci_pull_request <- function(files) {
  repo <- make_git_repo(list(
    "DESCRIPTION" = c("Package: ciPkg", "Version: 0.1.0", "Title: T",
      "Description: T.", "Author: A", "License: MIT"),
    "NAMESPACE" = "exportPattern(\"^[[:alpha:]]+\")",
    "R/a.R" = c("f <- function(x) {", "  y <- x + 1", "  y * 2", "}"),
    "tests/testthat/test-a.R" = "test_that('f', expect_equal(f(1), 4))"
  ))
  git(repo, "update-ref", "refs/remotes/origin/main", "HEAD")
  git(repo, "checkout", "-q", "-b", "pr")
  write_files(repo, files)
  git(repo, "commit", "-q", "-am", "pr")
  repo
}

# Deploys `files` (named list of lines) to origin/gh-pages, as the badge step
# would, without touching the checkout.
add_badge_branch <- function(repo, files) {
  entries <- vapply(names(files), function(name) {
    blob_file <- tempfile()
    writeLines(files[[name]], blob_file)
    sprintf("100644 blob %s\t%s\n", trimws(git(repo, "hash-object", "-w", blob_file)), name)
  }, character(1))
  # writeBin(): writeLines() would end lines with \r\n on Windows, and mktree
  # would keep the \r in the file names.
  tree <- tempfile()
  writeBin(charToRaw(paste(entries, collapse = "")), tree)
  tree_id <- trimws(processx::run("git", "mktree", wd = repo, stdin = tree)$stdout)
  commit <- trimws(git(repo, "commit-tree", tree_id, "-m", "badge"))
  git(repo, "update-ref", "refs/remotes/origin/gh-pages", commit)
}

run_ci <- function(repo, ...) {
  vars <- c(
    MUTATOR_PKG_DIR = repo, MUTATOR_OUT_DIR = tempfile("ci_out_"),
    MUTATOR_CORES = "1", MUTATOR_COVERAGE_GUIDED = "false", MUTATOR_TARGET_MARGIN = "",
    MUTATOR_CHANGES = "pr", GITHUB_BASE_REF = "main", GITHUB_STEP_SUMMARY = tempfile(),
    MUTATOR_BASELINE_BRANCH = "gh-pages", GITHUB_SHA = "0123456789abcdef"
  )
  extra <- c(...)
  vars[names(extra)] <- extra
  old <- Sys.getenv(names(vars), unset = NA)
  on.exit({
    if (any(!is.na(old))) do.call(Sys.setenv, as.list(old[!is.na(old)]))
    Sys.unsetenv(names(old)[is.na(old)])
  }, add = TRUE)
  do.call(Sys.setenv, as.list(vars))
  result <- suppressMessages(ci_env()$main())
  list(
    result = result, summary = readLines(vars[["GITHUB_STEP_SUMMARY"]]),
    out = list.files(vars[["MUTATOR_OUT_DIR"]], full.names = TRUE)
  )
}

test_that("CI mutates only the lines a pull request changes", {
  skip_if(Sys.which("git") == "")
  repo <- ci_pull_request(list("R/a.R" = c("f <- function(x) {", "  y <- x + 1", "  2 * y", "}")))
  on.exit(unlink(repo, recursive = TRUE, force = TRUE), add = TRUE)

  add_badge_branch(repo, list("mutation-summary.json" =
    '{"score": 66.3, "ci": [56.3, 75], "confidence": 0.95, "commit": "abcdef0123"}'))

  ci <- run_ci(repo)
  expect_identical(ci$result$changes$start, 3L)
  expect_length(ci$out, 0)
  expect_true(paste("Whole package: 66.3% (95% CI [56.3%, 75.0%]),",
    "at the last full run of `abcdef0`.") %in% ci$summary)
  expect_gt(ci$result$summary$tested, 0)
  expect_true(all(vapply(ci$result$mutants, function(m) m$loc$start_line, integer(1)) == 3L))
  expect_true("Mutated changed lines since `origin/main` only." %in% ci$summary)
})

test_that("CI reports no score when a pull request changes no R code", {
  skip_if(Sys.which("git") == "")
  repo <- ci_pull_request(list("DESCRIPTION" = c("Package: ciPkg", "Version: 0.2.0",
    "Title: T", "Description: T.", "Author: A", "License: MIT")))
  on.exit(unlink(repo, recursive = TRUE, force = TRUE), add = TRUE)

  add_badge_branch(repo, list("mutation-score.json" = '{"message": "66.3% -10.0/+8.7% (95% CI)"}'))

  ci <- run_ci(repo)
  expect_identical(ci$result$summary$tested, 0L)
  expect_true("**Score: none** (no mutant tested)" %in% ci$summary)
  expect_true("Whole package: 66.3% -10.0/+8.7% (95% CI), at the last full run." %in% ci$summary)
})

test_that("CI deploys a summary of whole-package runs with the badge", {
  skip_if(Sys.which("git") == "")
  repo <- ci_pull_request(list("R/a.R" = c("f <- function(x) {", "  y <- x + 1", "  2 * y", "}")))
  on.exit(unlink(repo, recursive = TRUE, force = TRUE), add = TRUE)

  ci <- run_ci(repo, MUTATOR_CHANGES = "", GITHUB_BASE_REF = "")
  expect_setequal(basename(ci$out), c("mutation-score.json", "mutation-summary.json"))
  summary <- jsonlite::read_json(grep("summary", ci$out, value = TRUE))
  expect_equal(summary$score, ci$result$summary$mutation_score)
  expect_identical(summary$commit, "0123456789abcdef")
  expect_false(any(grepl("Whole package", ci$summary)))
})
