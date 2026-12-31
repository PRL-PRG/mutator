# --- Coverage-guided test selection (the `coverage_guided` optimization) ------
# These helpers map, for the *unmutated* package, each source line to the set of
# test files that exercise it, so a mutant on a given line only needs to run those
# tests (and a mutant on an uncovered line cannot be killed at all). They are
# free-standing and argument-driven so they can be tested in isolation. Used only
# under the testthat strategy; see mutate_package(coverage_guided=).

# full_traversal also counts calls between functions inside local(), lists and
# environments. Without it, the tests that reach a line only that way are missed;
# covr ignores it before 4.1.0 (see untraced_function_ranges()).
# The others disable covr's comment-based exclusions (its "nocov" line and
# start/end range markers). Should probably remove now that we honour covr
# annotations.
covr_options <- list(
  covr.full_traversal = TRUE,
  covr.exclude_start = "<<mutator-no-exclude-start>>",
  covr.exclude_end = "<<mutator-no-exclude-end>>",
  covr.exclude_pattern = "<<mutator-no-exclude>>"
)

# Build the coverage-to-tests map with the chosen backend. Both backends return
# the same structure: list(by_file = <named by source basename> of trace records
# `list(first, last, tests = <test tokens>, ambiguous = <logical>)`), consumed by
# select_test_files(). Both run the suite once, doubling as the baseline check
build_coverage_test_map <- function(pkg_dir, backend = "per_test", cran = TRUE) {
  switch(backend,
    record_tests = build_coverage_map_record_tests(pkg_dir, cran = cran),
    per_file = ,
    per_test = build_coverage_map_reporter(pkg_dir, cran = cran, backend = backend),
    stop(sprintf("Unknown coverage backend '%s'.", backend), call. = FALSE)
  )
}

# record_tests backend: one covr run with covr.record_tests = TRUE. covr runs the
# package's tests/testthat.R harness (test_check()), which errors on any failing
# test, so a failing baseline surfaces as an error (fatal). Attribution comes from
# covr's per-test recording; because covr credits a covered trace to the *deepest
# test-directory frame*, code reached through a helper-*.R/setup-*.R wrapper is
# credited to the helper, not the test-*.R file Such traces are marked
# "ambiguous" so select_test_files() falls back to the full suite. Keyed by source
# basename (unique within R/) to sidestep covr's relative-vs-absolute paths.
build_coverage_map_record_tests <- function(pkg_dir, cran = TRUE) {
  old <- options(c(list(covr.record_tests = TRUE), covr_options))
  on.exit(options(old), add = TRUE)
  old_not_cran <- Sys.getenv("NOT_CRAN", unset = NA_character_)
  on.exit({
    if (is.na(old_not_cran)) {
      Sys.unsetenv("NOT_CRAN")
    } else {
      Sys.setenv(NOT_CRAN = old_not_cran)
    }
  }, add = TRUE)
  # package_coverage() runs the package harness in a child process, which
  # inherits this value. Keep its test selection consistent with mutant runs.
  Sys.setenv(NOT_CRAN = if (isTRUE(cran)) "false" else "true")
  cov <- covr::package_coverage(pkg_dir, type = "tests")

  # names(attr(cov, "tests")) look like "/abs/.../test-foo.R:2:3:2:28:3:28:2:2";
  # strip the trailing ":<int>"* srcref coordinates to recover the file path.
  test_keys <- names(attr(cov, "tests"))
  test_base <- basename(sub("(:[0-9]+)+$", "", test_keys))
  # covr's record_tests credits a covered trace to the *deepest test-directory
  # frame on the call stack*. When a test drives package code through a function
  # defined in a helper-*.R / setup-*.R file (a very common pattern, e.g. a
  # roundtrip wrapper), covr credits the helper, not the test-*.R file, so the
  # real triggering test is unknown. We mark such traces "ambiguous" and run the
  # full suite for them rather than risk excluding the killing test. Only files
  # whose name starts with "test" are real, selectable testthat files.
  is_real_test <- grepl("^test", test_base)
  tokens <- ifelse(is_real_test,
    sub("\\.[rR]$", "", sub("^test-?", "", test_base)), NA_character_)

  by_file <- list()
  for (tr in cov) {
    sr <- tr$srcref
    if (is.null(sr)) next
    fbase <- basename(attr(sr, "srcfile")$filename)
    test_idx <- if (!is.null(tr$tests)) unique(tr$tests[, "test"]) else integer(0)
    rec <- list(
      first = sr[1L], last = sr[3L],
      tests = tokens[test_idx],
      ambiguous = any(!is_real_test[test_idx])
    )
    by_file[[fbase]] <- c(by_file[[fbase]], list(rec))
  }
  list(by_file = by_file)
}

# Codegen for the covr counter reset/snapshot helpers used by the per-file
# coverage drivers (testthat per_file and tinytest). Defines `reset()` (zero every
# trace counter) and `snap()` (collect the non-zero traces as list(file, first,
# last)). covr versions after 3.6.5 provide current_coverage(), which returns the
# coverage so far and can zero the counts; they keep the counts in C until they
# are read, so their internal .counters can't be read directly. With older
# versions, which count in R, .counters is read and zeroed directly (covr's own
# clear_counters() *removes* entries, which breaks counting).
# Emitted inside a `local({ ... })` so `ns`, `rec`, `reset`, `snap` stay scoped.
covr_perfile_counter_helpers <- function() {
  c(
    "  ns <- asNamespace('covr')",
    "  rec <- function(e) {",
    "    v <- tryCatch(e$value, error = function(...) NULL)",
    "    if (!isTRUE(is.numeric(v) && length(v) == 1L && v > 0)) return(NULL)",
    "    sr <- e$srcref",
    "    fn <- tryCatch(basename(attr(sr, 'srcfile')$filename), error = function(...) NA_character_)",
    "    if (is.na(fn)) return(NULL)",
    "    list(file = fn, first = as.integer(sr[[1L]]), last = as.integer(sr[[3L]]))",
    "  }",
    "  if (exists('current_coverage', envir = ns, inherits = FALSE)) {",
    "    current_coverage <- get('current_coverage', envir = ns)",
    "    reset <- function() invisible(current_coverage(reset = TRUE))",
    "    snap <- function() Filter(Negate(is.null), lapply(unclass(current_coverage()), rec))",
    "  } else {",
    "    CT <- get('.counters', ns)",
    "    reset <- function() for (k in ls(CT)) { e <- CT[[k]]; if (is.list(e)) { e$value <- 0L; CT[[k]] <- e } }",
    "    snap <- function() Filter(Negate(is.null), lapply(ls(CT), function(k) rec(CT[[k]])))",
    "  }"
  )
}

# The test token of a capture key: "test-foo.R" -> "foo", "test-foo.R@12" -> "foo@12".
capture_token <- function(key) sub("^test[-_]?(.*)\\.[rR](@[0-9]+)?$", "\\1\\2", key)

# Invert a coverage capture (named by test file, or "<test file>@<line>" for the
# per_test backend, each a list of list(file, first, last) traces) into the
# by_file record structure consumed by select_test_files(). Attribution is exact, so `ambiguous` is always FALSE; each
# (file, first, last) trace accumulates the set of test tokens whose run covered it.
invert_perfile_capture <- function(captured) {
  agg <- list()
  for (f in names(captured)) {
    token <- capture_token(f)
    for (h in captured[[f]]) {
      key <- paste(h$file, h$first, h$last, sep = "\r")
      if (is.null(agg[[key]])) {
        agg[[key]] <- list(file = h$file, first = h$first, last = h$last, tests = character())
      }
      agg[[key]]$tests <- c(agg[[key]]$tests, token)
    }
  }
  by_file <- list()
  for (k in agg) {
    rec <- list(first = k$first, last = k$last, tests = unique(k$tests), ambiguous = FALSE)
    by_file[[k$file]] <- c(by_file[[k$file]], list(rec))
  }
  list(by_file = by_file)
}

# R code (a character vector of commands) run inside covr's instrumented session
# by the per_file and per_test backends. It runs the suite ONCE through a testthat
# reporter that zeroes covr's trace counters when a test file (per_file) or a
# top-level test block (per_test) starts and snapshots the non-zero ones when it
# ends, so each covered line is attributed to exactly what was running, with no
# helper/setup files misattributed. per_test keys a block by its test file and the
# line of its top-level call ("test-foo.R@12"); top-level code outside the blocks
# is keyed by the test file alone. per_test also records the time spent under each
# key, for test prioritization. Failures are summed so the run also serves as the
# baseline check.
perfile_collect_code <- function(testdir, out, not_cran, pkgname,
                                 harness_args = list(), per_test = FALSE) {
  harness_args_expr <- paste(
    deparse(harness_args, width.cutoff = 500L),
    collapse = " "
  )
  reporter_methods <- if (per_test) {
    c(
      "    cov_key = NA_character_, depth = 0L, cov_time = list(), since = NULL,",
      "    start_file = function(filename, ...) { self$cov_cur <- as.character(filename); self$cov_key <- self$cov_cur; self$depth <- 0L; self$since <- Sys.time(); reset() },",
      # The outermost call with a srcref in the test file is its top-level block.
      "    start_test = function(context, test) {",
      "      if (self$depth == 0L) {",
      "        self$flush()",
      "        for (cl in sys.calls()) {",
      "          sr <- attr(cl, 'srcref')",
      "          if (!is.null(sr) && identical(basename(attr(sr, 'srcfile')$filename), self$cov_cur)) {",
      "            self$cov_key <- paste0(self$cov_cur, '@', sr[[1L]]); break",
      "          }",
      "        }",
      "      }",
      "      self$depth <- self$depth + 1L",
      "    },",
      "    end_test = function(context, test) {",
      "      self$depth <- self$depth - 1L",
      "      if (self$depth == 0L) { self$flush(); self$cov_key <- self$cov_cur }",
      "    },",
      "    end_file = function(...) self$flush(),",
      "    flush = function() {",
      "      key <- self$cov_key; now <- Sys.time()",
      "      self$cov_captured[[key]] <- c(self$cov_captured[[key]], snap()); reset()",
      "      self$cov_time[[key]] <- sum(self$cov_time[[key]], as.numeric(now - self$since, units = 'secs'))",
      "      self$since <- now",
      "    }))"
    )
  } else {
    c(
      "    start_file = function(filename, ...) { self$cov_cur <- as.character(filename); reset() },",
      "    end_file = function(...) { self$cov_captured[[self$cov_cur]] <- snap() }))"
    )
  }
  c(
    sprintf("Sys.setenv(NOT_CRAN = %s)", deparse(not_cran)),
    "local({",
    covr_perfile_counter_helpers(),
    "  Rep <- R6::R6Class('MutatorPerFileCov', inherit = testthat::Reporter, public = list(",
    "    cov_cur = NA_character_, cov_captured = list(),",
    reporter_methods,
    "  rep <- Rep$new(); nfail <- NA_integer_",
    sprintf("  test_args <- %s", harness_args_expr),
    sprintf("  base_args <- list(%s, package = %s, reporter = rep, stop_on_failure = FALSE, load_package = 'installed')", deparse(testdir), deparse(pkgname)),
    "  err <- tryCatch({ res <- do.call(testthat::test_dir, c(base_args, test_args)); df <- as.data.frame(res); nfail <- sum(df$failed) + sum(df$error, na.rm = TRUE); NA_character_ }, error = function(e) conditionMessage(e))",
    sprintf("  saveRDS(list(captured = rep$cov_captured, times = rep$cov_time, nfail = nfail, err = err), %s)", deparse(out)),
    "})"
  )
}

# per_file and per_test backends: instrument the package once, then run the suite
# a single time under perfile_collect_code()'s reporter, which attributes coverage
# per test file or per test block directly (no record_tests, no helper-attribution
# collapse, so no "ambiguous" fallback). Cost is about one full instrumented run.
build_coverage_map_reporter <- function(pkg_dir, cran = TRUE, backend = "per_test") {
  if (!requireNamespace("R6", quietly = TRUE)) {
    stop(sprintf("Package 'R6' is required for the %s coverage backend.", backend),
      call. = FALSE)
  }
  testdir <- file.path(pkg_dir, "tests", "testthat")
  harness_args <- extract_harness_test_args(
    file.path(pkg_dir, "tests", "testthat.R")
  )
  out <- tempfile("mutator_perfile_cov_", fileext = ".rds")
  on.exit(unlink(out), add = TRUE)
  code <- perfile_collect_code(
    testdir = testdir, out = out,
    not_cran = if (isTRUE(cran)) "false" else "true",
    pkgname = get_package_name(pkg_dir),
    harness_args = harness_args,
    per_test = identical(backend, "per_test")
  )
  old <- options(covr_options)
  on.exit(options(old), add = TRUE)
  covr::package_coverage(pkg_dir, type = "none", code = code)

  if (!file.exists(out)) {
    stop(sprintf("%s coverage run produced no result (the instrumented test run did not complete).", backend),
      call. = FALSE)
  }
  res <- readRDS(out)
  if (!is.na(res$err)) {
    stop(sprintf("%s coverage run failed: %s", backend, res$err), call. = FALSE)
  }
  if (isTRUE(res$nfail > 0)) {
    stop(sprintf("baseline test suite failed (%d failing test(s)) during %s coverage.", res$nfail, backend),
      call. = FALSE)
  }

  add_durations(invert_perfile_capture(res$captured), res$times)
}

# `times`: seconds by capture key, used to prioritize tests and size timeouts.
add_durations <- function(map, times) {
  if (length(times) > 0L) {
    map$durations <- vapply(times, function(t) t, numeric(1))
    names(map$durations) <- capture_token(names(times))
  }
  map
}

# R code run inside covr's instrumented session to attribute coverage per tinytest
# file. tinytest has no reporter hooks, so we drive its files one at a time:
# reset covr's counters, run one inst/tinytest file, snapshot the non-zero traces.
# `at_home` is the tinytest analog of NOT_CRAN. Failures are summed as the baseline
# check. The instrumented package is installed by covr, so S4 dispatch is correct
# even for packages the dev-mode (load_all) runner cannot handle.
tinytest_perfile_collect_code <- function(testdir, out, cran) {
  c(
    sprintf("Sys.setenv(NOT_CRAN = %s)", deparse(if (isTRUE(cran)) "false" else "true")),
    sprintf("testdir <- %s", deparse(testdir)),
    sprintf("out <- %s", deparse(out)),
    sprintf("at_home <- %s", deparse(!isTRUE(cran))),
    "local({",
    covr_perfile_counter_helpers(),
    "  files <- dir(testdir, pattern = '^test.*\\\\.[rR]$')",
    "  captured <- list(); times <- list(); nfail <- 0L",
    "  oldwd <- getwd()",
    "  on.exit(setwd(oldwd), add = TRUE)",
    "  setwd(testdir)",
    "  err <- tryCatch({",
    "    for (f in files) {",
    "      reset()",
    "      since <- Sys.time()",
    "      res <- tinytest::run_test_file(f, at_home = at_home, verbose = 0)",
    "      nfail <- nfail + sum(!vapply(res, isTRUE, logical(1)))",
    "      times[[f]] <- as.numeric(difftime(Sys.time(), since, units = 'secs'))",
    "      captured[[f]] <- snap()",
    "    }",
    "    NA_character_",
    "  }, error = function(e) conditionMessage(e))",
    "  saveRDS(list(captured = captured, times = times, nfail = nfail, err = err), out)",
    "})"
  )
}

# tinytest coverage map: instrument the package once with covr, then run each
# inst/tinytest file individually under tinytest_perfile_collect_code() to
# attribute coverage per test file (exact, no "ambiguous" fallback). `backend` is
# accepted for a uniform framework signature but ignored (tinytest has a single
# driver). Returns the same by_file structure the testthat backends produce.
build_coverage_map_tinytest <- function(pkg_dir, backend = NULL, cran = TRUE) {
  if (!requireNamespace("tinytest", quietly = TRUE)) {
    stop("Package 'tinytest' is required for coverage-guided tinytest runs.", call. = FALSE)
  }
  testdir <- normalizePath(file.path(pkg_dir, "inst", "tinytest"), mustWork = TRUE)
  out <- tempfile("mutator_tinytest_cov_", fileext = ".rds")
  on.exit(unlink(out), add = TRUE)
  code <- tinytest_perfile_collect_code(testdir = testdir, out = out, cran = cran)
  old <- options(covr_options)
  on.exit(options(old), add = TRUE)
  covr::package_coverage(pkg_dir, type = "none", code = code)

  if (!file.exists(out)) {
    stop("tinytest coverage run produced no result (the instrumented test run did not complete).",
      call. = FALSE)
  }
  res <- readRDS(out)
  if (!is.na(res$err)) {
    stop(sprintf("tinytest coverage run failed: %s", res$err), call. = FALSE)
  }
  if (isTRUE(res$nfail > 0)) {
    stop(sprintf("baseline test suite failed (%d failing test(s)) during tinytest coverage.", res$nfail),
      call. = FALSE)
  }

  add_durations(invert_perfile_capture(res$captured), res$times)
}

# Decide which test files to run for a mutant at [start_line, end_line] of source
# file `src_basename`. Returns "UNCOVERED" (no test reaches the line -> auto
# SURVIVED), "RUN_ALL" (run the full suite), or a character vector of test tokens.
# Precision ladder (covr's per-expression srcrefs differ from our raw parse
# srcref, so we match by overlap, not equality):
#   - file absent from coverage -> "UNCOVERED"
#   - any contributing trace is "ambiguous" (covered via a helper/setup file, so
#     the real triggering test is unknown) -> "RUN_ALL" (never exclude the killer)
#   - traces overlapping the mutated range -> union of their test tokens
#   - no overlap (e.g. an untraced `function(){` line) -> all tokens for the file
#   - covered only at load time (no test) -> "RUN_ALL" (sound: line is reachable)
# Note that we have ratehr fine-grained information about which test files cover which lines, 
# but testthat only allows per-file filtering when running the test suite of a package.
select_test_files <- function(cov_map, src_basename, start_line, end_line) {
  records <- cov_map$by_file[[src_basename]]
  if (is.null(records)) {
    return("UNCOVERED")
  }
  # Decide from a candidate set of trace records: NULL if the set is empty (caller
  # tries the next rung), "RUN_ALL" if attribution is ambiguous or there are no
  # selectable test tokens, otherwise the union of test tokens.
  decide <- function(recs) {
    if (length(recs) == 0) {
      return(NULL)
    }
    if (any(vapply(recs, function(r) isTRUE(r$ambiguous), logical(1)))) {
      return("RUN_ALL")
    }
    toks <- unique(unlist(lapply(recs, function(r) r$tests)))
    toks <- toks[!is.na(toks)]
    if (length(toks) > 0) toks else "RUN_ALL"
  }
  # Overlap: skipped when the mutation engine gave no line range (NA), in
  # which case we drop straight to the file-level region fallback below.
  if (!is.na(start_line) && !is.na(end_line)) {
    overlapping <- Filter(
      function(r) r$first <= end_line && r$last >= start_line, records
    )
    decided <- decide(overlapping)
    if (!is.null(decided)) {
      return(decided)
    }
  }
  decided <- decide(records)
  if (!is.null(decided)) {
    return(decided)
  }
  "RUN_ALL"
}

# Build an anchored testthat `filter` regex selecting exactly `tokens`. Every
# regex metacharacter in a token is escaped (test file names commonly contain ".").
coverage_filter_regex <- function(tokens) {
  escaped <- gsub("(\\W)", "\\\\\\1", tokens, perl = TRUE)
  paste0("^(", paste(escaped, collapse = "|"), ")$")
}

# Build a run_test_dir()/test_package() `pattern` regex selecting the tinytest
# files for `tokens` (file basenames with the test-/test_ prefix and extension
# stripped; see invert_perfile_capture). testthat filters on the stripped token
# while tinytest matches the whole file name, so the pattern re-adds the prefix
# and extension.
coverage_pattern_regex <- function(tokens) {
  escaped <- gsub("(\\W)", "\\\\\\1", tokens, perl = TRUE)
  paste0("^test[-_]?(", paste(escaped, collapse = "|"), ")\\.[rR]$")
}

# The file part of a selected test token: per_test tokens are "<file token>@<line>",
# the top-level test block starting at that line; a bare file token selects the
# whole file.
test_token_file <- function(tokens) sub("@[0-9]+$", "", tokens)

# Filter tokens of every test file under tests/testthat/ (used to intersect a
# coverage selection with any `filter` the package's harness already passes).
list_test_tokens <- function(pkg_dir) {
  files <- list.files(
    file.path(pkg_dir, "tests", "testthat"),
    pattern = "^test.*\\.[rR]$"
  )
  sub("\\.[rR]$", "", sub("^test-?", "", files))
}
