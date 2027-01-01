skip_on_cran()
skip_on_os("windows")

local_pool <- function(env = parent.frame()) {
  pkg_dir <- make_fork_package()
  pool <- new_session_pool("fork", pkg_dir, "pkgload")
  do.call(on.exit, list(bquote({
    close_session_pool(.(pool))
    unlink(.(dirname(pkg_dir)), recursive = TRUE)
  }), add = TRUE), envir = env)
  pool
}

# A package with one mutant its test kills, one it does not, and a dependency.
make_fork_package <- function() {
  pkg_dir <- file.path(tempfile("forkpkg_"), "forkpkg")
  dir.create(file.path(pkg_dir, "R"), recursive = TRUE)
  dir.create(file.path(pkg_dir, "tests", "testthat"), recursive = TRUE)
  writeLines(c(
    "Package: forkpkg", "Version: 0.1.0", "Title: t", "Description: t.",
    "Author: a", "License: MIT", "Imports: tools"
  ), file.path(pkg_dir, "DESCRIPTION"))
  writeLines("export(add, minus)", file.path(pkg_dir, "NAMESPACE"))
  writeLines(c("add <- function(x, y) x + y", "minus <- function(x, y) x - y"),
             file.path(pkg_dir, "R", "add.R"))
  writeLines("library(testthat)\ntest_check(\"forkpkg\")", file.path(pkg_dir, "tests", "testthat.R"))
  writeLines("test_that(\"add\", expect_equal(add(1, 2), 3))",
             file.path(pkg_dir, "tests", "testthat", "test-add.R"))
  pkg_dir
}

run_forked <- function(pool, body, args = list(), timeout_seconds = 30) {
  run_job_sync(start_dev_tests_job(
    tempdir(), timeout_seconds, full_log = FALSE, body = body, args = args, session_pool = pool
  ))
}

test_that("a fork reports passes, failures and errors", {
  pool <- local_pool()
  passed <- run_forked(pool, function(n) structure(n, test_seconds = 2), list(n = 0L))
  expect_true(passed$passed)
  expect_identical(passed$test_seconds, 2)
  expect_match(run_forked(pool, function() 3L)$failure, "3 failing test")
  expect_match(run_forked(pool, function() stop("cannot load"))$failure, "cannot load")
  # All of them ran in forks of the same server.
  expect_length(pool$idle, 1L)
})

test_that("a server is not used again after a fork crashed or deleted its files", {
  pool <- local_pool()
  crash <- run_forked(pool, function() tools::pskill(Sys.getpid(), 9L))
  expect_match(crash$failure, "crashed")
  expect_length(pool$idle, 0L)
  # As R does when it crashes.
  expect_true(run_forked(pool, function() unlink(tempdir(), recursive = TRUE))$passed)
  expect_length(pool$idle, 0L)
  writes <- run_forked(pool, function() {
    writeLines("x", tempfile())
    0L
  })
  expect_true(writes$passed)
  expect_length(pool$idle, 1L)
})

test_that("a fork leaves nothing behind for the next one", {
  pool <- local_pool()
  dirty <- run_forked(pool, function() {
    assign("leftover", 1, envir = globalenv())
    options(mutator.leftover = 1)
    Sys.setenv(MUTATOR_LEFTOVER = "1")
    writeLines("x", file.path(tempdir(), "leftover"))
    0L
  })
  expect_true(dirty$passed)
  clean <- run_forked(pool, function() {
    sum(
      exists("leftover", envir = globalenv()), !is.null(getOption("mutator.leftover")),
      nzchar(Sys.getenv("MUTATOR_LEFTOVER")), file.exists(file.path(tempdir(), "leftover"))
    )
  })
  expect_true(clean$passed)
  expect_length(pool$idle, 1L)
})

test_that("a hanging fork is killed with its server, and the next one runs", {
  pool <- local_pool()
  pid_file <- tempfile("pid_")
  on.exit(unlink(pid_file), add = TRUE)
  hang <- run_forked(pool, function(pid_file) {
    writeLines(as.character(Sys.getpid()), pid_file)
    repeat Sys.sleep(0.1)
  }, list(pid_file = pid_file), timeout_seconds = 3)
  expect_match(hang$hang, "elapsed time limit")
  expect_length(pool$idle, 0L)
  Sys.sleep(0.5)
  # Signal 0 only tests whether the process exists.
  expect_false(tools::pskill(as.integer(readLines(pid_file)), 0L))
  expect_true(run_forked(pool, function() 0L)$passed)
})

test_that("the output of a fork goes to the job's log", {
  pool <- local_pool()
  out_file <- tempfile()
  on.exit(unlink(out_file), add = TRUE)
  process <- start_session_process(pool, function() {
    cat("to stdout\n")
    message("to stderr")
    0L
  }, list(), out_file)
  while (process$is_alive()) Sys.sleep(0.05)
  expect_setequal(readLines(out_file), c("to stdout", "to stderr"))
})

test_that("session = 'fork' gives the verdicts of new sessions", {
  skip_if_not_installed("pkgload")
  pkg_dir <- make_fork_package()
  on.exit(unlink(dirname(pkg_dir), recursive = TRUE))
  forks <- 0L
  start <- start_session_process
  testthat::local_mocked_bindings(start_session_process = function(...) {
    forks <<- forks + 1L
    start(...)
  })
  run <- function(session) {
    suppressMessages(mutate_package(
      pkg_dir, cores = 2, max_line_deletions = 0, coverage_guided = FALSE, session = session
    ))$test_results
  }
  new <- run("new")
  expect_identical(forks, 0L)
  # Calibration passes in forks, so no separate check is needed.
  testthat::local_mocked_bindings(session_pool_works = function(...) stop("not needed"))
  forked <- run("fork")
  expect_gt(forks, length(new))
  expect_setequal(unlist(new), c("KILLED", "SURVIVED"))
  expect_identical(forked[names(new)], new)
})

test_that("mutator starts new sessions when forking is not possible", {
  expect_null(resolve_session_pool("new", test_framework("testthat"), "pkg"))
  expect_warning(
    expect_null(resolve_session_pool("fork", test_framework("tinytest-installed"), "pkg")),
    "installed package"
  )
  testthat::local_mocked_bindings(fork_supported = function() FALSE)
  expect_warning(
    expect_null(resolve_session_pool("fork", test_framework("testthat"), "pkg")),
    "cannot fork"
  )
})

test_that("mutator starts new sessions when the package fails in a fork", {
  skip_if_not_installed("pkgload")
  pkg_dir <- make_fork_package()
  on.exit(unlink(dirname(pkg_dir), recursive = TRUE))
  testthat::local_mocked_bindings(session_pool_works = function(...) FALSE)
  expect_warning(
    result <- suppressMessages(mutate_package(
      pkg_dir, cores = 1, max_line_deletions = 0, coverage_guided = FALSE, session = "fork"
    )),
    "fail in a forked R session"
  )
  expect_gt(result$summary$killed, 0)
})
