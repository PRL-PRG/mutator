skip_on_cran()

# A pool with a session that took 1 s to start and load, and passed `passes` suites.
fake_pool <- function(passes = 1L, mode = "reuse") {
  pool <- new_session_pool(mode, "pkg", character())
  pool$auto <- TRUE
  session <- list2env(list(passes = passes, killed = character(), r = list(kill_tree = function() NULL)))
  pool$idle <- list(session)
  pool$timings <- list(c(start = 0.4, load = 0.8, clean = 0.2))
  pool
}
ids <- function(n) paste0("m", seq_len(n))
plan <- function(n, cost) {
  stats::setNames(rep(list(list(action = "run", cost = cost)), n), ids(n))
}

test_that("sessions are reused for many quick mutants, not for few or slow ones", {
  saves <- function(n, cost, suite, passes = 1L) {
    reuse_saves_time(fake_pool(passes), ids(n), plan(n, cost), suite)
  }
  # As forcats and mutator.
  expect_true(saves(50, 0.5, 7))
  expect_false(saves(72, 10, 142))
  expect_false(saves(5, 0.5, 7))
  expect_false(saves(1000, 6, 20))
  # The checks that already ran are free.
  expect_false(saves(50, 0.1, 30, passes = 0L))
  expect_true(saves(50, 0.1, 30, passes = 1L))
})

test_that("mutants without a cost run the whole suite, and those that do not run save nothing", {
  pool <- fake_pool(2L)
  expect_false(reuse_saves_time(pool, ids(50), list(), 6))
  expect_true(reuse_saves_time(pool, ids(50), list(), 4))
  expect_true(reuse_saves_time(pool, ids(50), plan(50, NA), 4))
  expect_false(reuse_saves_time(pool, ids(50), plan(50, Inf), 6))
  not_run <- stats::setNames(rep(list(list(action = "survived")), 50), ids(50))
  expect_false(reuse_saves_time(pool, ids(50), not_run, 0.1))
})

test_that("session = 'auto' forks where possible, and closes a pool that does not pay off", {
  framework <- test_framework("testthat")
  expect_null(resolve_session_pool("auto", test_framework("tinytest-installed"), "pkg"))
  testthat::local_mocked_bindings(fork_supported = function() TRUE)
  expect_identical(resolve_session_pool("auto", framework, "pkg")$mode, "fork")
  testthat::local_mocked_bindings(fork_supported = function() FALSE)
  expect_identical(resolve_session_pool("auto", framework, "pkg")$mode, "reuse")

  fork <- fake_pool(mode = "fork")
  expect_silent(choose_session(fork, ids(1), plan(1, 100), 100))
  expect_true(pool_active(fork))
  reuse <- fake_pool()
  expect_message(choose_session(reuse, ids(1), plan(1, 100), 100), "would not save time")
  expect_false(pool_active(reuse))
})

test_that("session = 'auto' gives the verdicts of new sessions, without warnings", {
  skip_if_not_installed("pkgload")
  pkg_dir <- file.path(tempfile("autopkg_"), "autopkg")
  dir.create(file.path(pkg_dir, "R"), recursive = TRUE)
  dir.create(file.path(pkg_dir, "tests", "testthat"), recursive = TRUE)
  on.exit(unlink(dirname(pkg_dir), recursive = TRUE))
  writeLines(c("Package: autopkg", "Version: 0.1.0", "License: MIT"), file.path(pkg_dir, "DESCRIPTION"))
  writeLines("export(add, minus)", file.path(pkg_dir, "NAMESPACE"))
  writeLines(c("add <- function(x, y) x + y", "minus <- function(x, y) x - y"),
    file.path(pkg_dir, "R", "code.R"))
  writeLines("library(testthat)\ntest_check(\"autopkg\")", file.path(pkg_dir, "tests", "testthat.R"))
  writeLines("test_that(\"add\", expect_equal(add(1, 2), 3))",
    file.path(pkg_dir, "tests", "testthat", "test-add.R"))
  run <- function(session, ...) {
    mutate_package(pkg_dir, cores = 2, max_line_deletions = 0, coverage_guided = FALSE,
      session = session, ...)$test_results
  }
  new <- suppressMessages(run("new"))
  expect_setequal(unlist(new), c("KILLED", "SURVIVED"))

  if (fork_supported()) {
    suppressMessages(expect_message(forked <- run("auto"), "in a fork of a loaded R session"))
    expect_identical(forked[names(new)], new)
    # A package that fails in a fork.
    local({
      testthat::local_mocked_bindings(session_pool_works = function(...) FALSE)
      expect_no_warning(suppressMessages(expect_message(
        failed <- run("auto", timeout_seconds = 60), "fail in a forked R session"
      )))
      expect_identical(failed[names(new)], new)
    })
  }

  testthat::local_mocked_bindings(fork_supported = function() FALSE)
  # With and without calibration.
  for (timeout in list(NULL, 60)) {
    for (pays_off in c(TRUE, FALSE)) {
      saved <- reuse_saves_time
      local({
        testthat::local_mocked_bindings(reuse_saves_time = function(...) {
          expect_type(saved(...), "logical")
          pays_off
        })
        expect_no_warning(suppressMessages(expect_message(
          result <- run("auto", timeout_seconds = timeout),
          if (pays_off) "in reused R sessions" else "would not save time"
        )))
        expect_identical(result[names(new)], new)
      })
    }
  }
})
