skip_on_cran()
skip_if_not_installed("pkgload")

# `add`, `minus` and `twice` are tested; the mutants of `keep` survive.
make_reuse_package <- function(extra_test = character()) {
  pkg_dir <- file.path(tempfile("reusepkg_"), "reusepkg")
  dir.create(file.path(pkg_dir, "R"), recursive = TRUE)
  dir.create(file.path(pkg_dir, "tests", "testthat"), recursive = TRUE)
  writeLines(c(
    "Package: reusepkg", "Version: 0.1.0", "Title: t", "Description: t.",
    "Author: a", "License: MIT"
  ), file.path(pkg_dir, "DESCRIPTION"))
  writeLines("export(add, minus, twice, keep)", file.path(pkg_dir, "NAMESPACE"))
  writeLines(c(
    "add <- function(x, y) x + y", "minus <- function(x, y) x - y",
    "twice <- function(x) x * 2", "keep <- function(x) x / 3"
  ), file.path(pkg_dir, "R", "code.R"))
  writeLines("library(testthat)\ntest_check(\"reusepkg\")", file.path(pkg_dir, "tests", "testthat.R"))
  writeLines(c(
    "test_that(\"add\", expect_equal(add(1, 2), 3))",
    "test_that(\"minus\", expect_equal(minus(1, 2), -1))"
  ), file.path(pkg_dir, "tests", "testthat", "test-add.R"))
  writeLines(c("test_that(\"twice\", expect_equal(twice(3), 6))", extra_test),
    file.path(pkg_dir, "tests", "testthat", "test-twice.R"))
  pkg_dir
}

run_sessions <- function(pkg_dir, session, ...) {
  suppressMessages(mutate_package(
    pkg_dir, cores = 2, max_line_deletions = 0, coverage_guided = FALSE,
    session = session, ...
  ))$test_results
}

local_reuse_pool <- function(env = parent.frame()) {
  pkg_dir <- make_reuse_package()
  pool <- new_session_pool("reuse", pkg_dir, "pkgload")
  do.call(on.exit, list(bquote({
    close_session_pool(.(pool))
    unlink(.(dirname(pkg_dir)), recursive = TRUE)
  }), add = TRUE), envir = env)
  pool
}

run_reused <- function(pool, body, args = list(), timeout_seconds = 30) {
  run_job_sync(start_dev_tests_job(
    tempdir(), timeout_seconds, full_log = FALSE, body = body, args = args, session_pool = pool
  ))
}

test_that("a reused session is cleaned up between two runs", {
  pool <- local_reuse_pool()
  dirty <- run_reused(pool, function() {
    assign(".leftover", 1, envir = globalenv())
    options(mutator.leftover = 1, digits = 3)
    Sys.setenv(MUTATOR_LEFTOVER = "1", R_TESTS = "x")
    writeLines("x", file.path(tempdir(), "leftover"))
    attach(list(a = 1), name = "leftover")
    setwd(tempdir())
    set.seed(1, kind = "Wichmann-Hill")
    file(file.path(tempdir(), "con"), "w")
    sink(file.path(tempdir(), "sink"))
    registerS3method("print", "leftover", function(x, ...) NULL, envir = baseenv())
    0L
  })
  expect_true(dirty$passed)
  expect_length(pool$idle, 1L)
  process <- start_session_process(pool, function() {
    c(
      global = exists(".leftover", globalenv()), seed = exists(".Random.seed", globalenv()),
      option = !is.null(getOption("mutator.leftover")), digits = getOption("digits") == 3,
      new_env = nzchar(Sys.getenv("MUTATOR_LEFTOVER")), env = nzchar(Sys.getenv("R_TESTS")),
      file = file.exists(file.path(tempdir(), "leftover")), search = "leftover" %in% search(),
      wd = normalizePath(getwd()) == normalizePath(tempdir()), rng = RNGkind()[[1L]] == "Wichmann-Hill",
      connection = any(grepl("con$", showConnections()[, "description"])),
      sink = sink.number() > 0L,
      method = !is.null(utils::getS3method("print", "leftover", optional = TRUE))
    )
  }, list(), tempfile())
  while (process$is_alive()) Sys.sleep(0.05)
  left <- process$get_result()
  expect_identical(names(left)[left], character())
})

test_that("a reused session reports failures and errors, and does not survive a hang", {
  pool <- local_reuse_pool()
  expect_match(run_reused(pool, function() 3L)$failure, "3 failing test")
  expect_match(run_reused(pool, function() stop("cannot load"))$failure, "cannot load")
  expect_length(pool$idle, 1L)
  expect_match(run_reused(pool, function() repeat Sys.sleep(0.1), timeout_seconds = 2)$hang, "time limit")
  expect_length(pool$idle, 0L)
  expect_match(run_reused(pool, function() quit("no"))$failure, "crashed")
  expect_length(pool$idle, 0L)
})

test_that("session = 'reuse' gives the verdicts of new sessions", {
  pkg_dir <- make_reuse_package()
  on.exit(unlink(dirname(pkg_dir), recursive = TRUE))
  new <- run_sessions(pkg_dir, "new")
  expect_setequal(unlist(new), c("KILLED", "SURVIVED"))
  # The baseline and calibration ran in the same session: no other check is needed.
  second <- NULL
  check <- needs_second_pass
  testthat::local_mocked_bindings(needs_second_pass = function(pool) second <<- check(pool))
  expect_no_warning(reused <- run_sessions(pkg_dir, "reuse"))
  expect_identical(reused[names(new)], new)
  expect_false(second)
  # Without calibration, it is.
  expect_no_warning(reused <- run_sessions(pkg_dir, "reuse", timeout_seconds = 60))
  expect_identical(reused[names(new)], new)
})

test_that("sessions restart after some mutants, with a canary run if any was killed", {
  pkg_dir <- make_reuse_package()
  on.exit(unlink(dirname(pkg_dir), recursive = TRUE))
  new <- run_sessions(pkg_dir, "new")
  filters <- list()
  start <- start_canary
  testthat::local_mocked_bindings(
    session_max_mutants = 1L,
    start_canary = function(..., test_filter) {
      filters[length(filters) + 1L] <<- list(test_filter)
      start(..., test_filter = test_filter)
    }
  )
  expect_no_warning(reused <- run_sessions(pkg_dir, "reuse"))
  expect_identical(reused[names(new)], new)
  expect_length(filters, sum(new == "KILLED"))
  # Each only runs the file that killed the mutant.
  expect_setequal(unlist(filters), c("^(add)$", "^(twice)$"))
})

test_that("mutants killed in a session that fails its canary run again in a new R", {
  pkg_dir <- make_reuse_package()
  on.exit(unlink(dirname(pkg_dir), recursive = TRUE))
  new <- run_sessions(pkg_dir, "new")
  # The tests of each canary's copy of the package fail.
  start <- start_canary
  testthat::local_mocked_bindings(
    start_canary = function(pool, session, context, copy_package, ...) {
      start(pool, session, context, function(root) {
        copy <- copy_package(root)
        for (file in list.files(file.path(copy, "tests", "testthat"), full.names = TRUE)) {
          writeLines("test_that(\"broken\", expect_true(FALSE))", file)
        }
        copy
      }, ...)
    },
    max_failed_canaries = 1L
  )
  expect_warning(reused <- run_sessions(pkg_dir, "reuse"), "cleanup does not undo")
  expect_identical(reused[names(new)], new)
})

test_that("mutator starts new sessions if the package fails its second run in one", {
  # Nothing unsets a variable of a package that stays loaded.
  pkg_dir <- make_reuse_package(c(
    "test_that(\"once\", {",
    "  key <- getNamespaceInfo(\"tools\", \"dynlibs\")",
    "  expect_false(identical(key, \"seen\"))",
    "  info <- asNamespace(\"tools\")[[\".__NAMESPACE__.\"]]",
    "  assign(\"dynlibs\", \"seen\", envir = info)",
    "})"
  ))
  on.exit(unlink(dirname(pkg_dir), recursive = TRUE))
  new <- run_sessions(pkg_dir, "new")
  expect_setequal(unlist(new), c("KILLED", "SURVIVED"))
  for (timeout in list(NULL, 60)) {
    expect_warning(
      reused <- run_sessions(pkg_dir, "reuse", timeout_seconds = timeout),
      "fail in a reused R session"
    )
    expect_identical(reused[names(new)], new)
  }
})

test_that("a canary runs the file that failed, or else all those of the mutant", {
  plan <- list(test_filter = "^(a)$", next_stage = list(test_filter = "^(b)$"))
  expect_identical(canary_filters("test-c.R", plan, coverage_filter_regex), "^(c)$")
  expect_identical(
    canary_filters("dir/test_c.R", plan, coverage_pattern_regex), "^test[-_]?(c)\\.[rR]$"
  )
  expect_identical(canary_filters(NULL, plan, coverage_filter_regex), c("^(a)$", "^(b)$"))
  expect_identical(canary_filters(NULL, NULL, coverage_filter_regex), NA_character_)
})
