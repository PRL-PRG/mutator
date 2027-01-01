skip_on_cran()
skip_if_not_installed("pkgload")

swap_code <- c(
  "add <- function(x, y) x + y",
  "print.swapped <- function(x, ...) { cat('original'); invisible(x) }",
  "at_load <- function() 1",
  "through_load <- function() at_load()",
  "constant <- through_load()",
  "by_name <- function() 2",
  "other <- do.call('by_name', list())",
  "twice <- function() 1",
  "twice <- function() 2",
  "if (TRUE) conditional <- function() 1"
)

make_swap_package <- function(code = swap_code) {
  pkg_dir <- file.path(tempfile("swappkg_"), "swappkg")
  dir.create(file.path(pkg_dir, "R"), recursive = TRUE)
  writeLines(c(
    "Package: swappkg", "Version: 0.1.0", "Title: t", "Description: t.",
    "Author: a", "License: MIT"
  ), file.path(pkg_dir, "DESCRIPTION"))
  writeLines(c("export(add)", "S3method(print, swapped)"), file.path(pkg_dir, "NAMESPACE"))
  writeLines(code, file.path(pkg_dir, "R", "code.R"))
  pkg_dir
}

# A copy of the package with `from` replaced by `to` in its code.
make_mutant <- function(pkg_dir, from, to, env = parent.frame()) {
  root <- tempfile("mutant_")
  do.call(on.exit, list(bquote(unlink(.(root), recursive = TRUE)), add = TRUE), envir = env)
  dir.create(root)
  file.copy(pkg_dir, root, recursive = TRUE)
  path <- file.path(root, "swappkg", "R", "code.R")
  writeLines(sub(from, to, readLines(path), fixed = TRUE), path)
  list(src = file.path(pkg_dir, "R", "code.R"), pkg = file.path(root, "swappkg"))
}

run_body <- function(pool, swap, body, args = list()) {
  process <- start_session_process(pool, body, c(args, not_cran = "true"), tempfile(), swap)
  while (process$is_alive()) Sys.sleep(0.02)
  list(value = process$get_result(), on_base = process$on_base())
}

test_that("only functions that loading the package does not use are swappable", {
  pkg_dir <- make_swap_package()
  on.exit(unlink(dirname(pkg_dir), recursive = TRUE))
  file <- swappable_functions(pkg_dir)[["code.R"]]
  defined <- vapply(file$exprs, defined_function, "")
  expect_identical(defined[file$swappable], c("add", "print.swapped"))

  write("Encoding: latin1", file.path(pkg_dir, "DESCRIPTION"), append = TRUE)
  expect_null(swappable_functions(pkg_dir))
})

test_that("S3 methods that loading the package may call are not swappable", {
  pkg_dir <- make_swap_package(c(
    "area <- function(x) UseMethod('area')",
    "area.default <- function(x) side(x)",
    "side <- function(x) 1",
    "size <- area(1)",
    "label <- paste(structure(1, class = 'loaded'))",
    "as.character.loaded <- function(x, ...) 'a'",
    "as.character.later <- function(x, ...) 'b'"
  ))
  on.exit(unlink(dirname(pkg_dir), recursive = TRUE))
  file <- swappable_functions(pkg_dir)[["code.R"]]
  defined <- vapply(file$exprs, defined_function, "")
  expect_identical(defined[file$swappable], "as.character.later")
})

test_that("a mutant is swapped if it changes one swappable function", {
  pkg_dir <- make_swap_package()
  on.exit(unlink(dirname(pkg_dir), recursive = TRUE))
  functions <- swappable_functions(pkg_dir)
  swap <- function(from, to) find_swap(functions, make_mutant(pkg_dir, from, to, parent.frame(2L)))
  expect_identical(swap("x + y", "x - y")[c("name", "index")], list(name = "add", index = 1L))
  expect_null(swap("at_load <- function() 1", "at_load <- function() 0"))
  expect_null(swap("constant <- through_load()", ""))
  expect_null(swap("add <-", "sum2 <-"))
  expect_null(swap("x + y", "x +"))
  expect_null(swap("x + y", "x + y # comment"))
})

session_modes <- c("reuse", if (.Platform$OS.type == "unix") "fork")

test_that("a swapped mutant replaces the function everywhere, for this run only", {
  pkg_dir <- make_swap_package()
  on.exit(unlink(dirname(pkg_dir), recursive = TRUE))
  functions <- swappable_functions(pkg_dir)
  add <- find_swap(functions, make_mutant(pkg_dir, "x + y", "x - y"))
  method <- find_swap(functions, make_mutant(pkg_dir, "'original'", "'mutant'"))
  body <- function(preloaded = FALSE, not_cran) {
    c(
      getExportedValue("swappkg", "add")(3, 1), get("add")(3, 1),
      utils::capture.output(print(structure(1, class = "swapped")))
    )
  }
  for (mode in session_modes) {
    pool <- new_session_pool(mode, pkg_dir, "pkgload")
    expect_identical(run_body(pool, add, body), list(value = c("2", "2", "original"), on_base = TRUE))
    expect_identical(run_body(pool, method, body), list(value = c("4", "4", "mutant"), on_base = TRUE))
    expect_identical(run_body(pool, list(), body), list(value = c("4", "4", "original"), on_base = TRUE))
    expect_length(pool$idle, 1L)
    close_session_pool(pool)
    # In a session that has not used the method yet.
    pool <- new_session_pool(mode, pkg_dir, "pkgload")
    expect_identical(run_body(pool, method, body)$value, c("4", "4", "mutant"))
    expect_identical(run_body(pool, list(), body)$value, c("4", "4", "original"))
    close_session_pool(pool)
  }
})

test_that("a reused session restores what tests change in the loaded package", {
  pkg_dir <- make_swap_package(c(swap_code, "counter <- 0"))
  on.exit(unlink(dirname(pkg_dir), recursive = TRUE))
  pool <- new_session_pool("reuse", pkg_dir, "pkgload")
  on.exit(close_session_pool(pool), add = TRUE)
  dirty <- run_body(pool, list(), function(preloaded = FALSE, not_cran) {
    ns <- asNamespace("swappkg")
    unlockBinding("counter", ns)
    assign("counter", 1, envir = ns)
    registerS3method("format", "swapped", function(x, ...) "test", envir = ns)
  })
  expect_true(dirty$on_base)
  clean <- run_body(pool, list(), function(preloaded = FALSE, not_cran) {
    list(asNamespace("swappkg")$counter,
         is.null(utils::getS3method("format", "swapped", optional = TRUE)))
  })
  expect_identical(clean, list(value = list(0, TRUE), on_base = TRUE))
  # Loading a mutant and then using the loaded package again.
  loaded <- run_body(pool, NULL, function(pkg, preloaded = FALSE, not_cran) {
    pkgload::load_all(pkg, quiet = TRUE)
    asNamespace("swappkg")$add(3, 1)
  }, list(pkg = make_mutant(pkg_dir, "x + y", "x - y")$pkg))
  expect_identical(loaded, list(value = 2, on_base = FALSE))
  after <- run_body(pool, list(), function(preloaded = FALSE, not_cran) asNamespace("swappkg")$add(3, 1))
  expect_identical(after, list(value = 4, on_base = TRUE))
})

test_that("a package that stores mutable state is loaded for each mutant", {
  body <- function(preloaded = FALSE, not_cran) preloaded
  for (state in c("cache <- new.env()", "count <- local({ n <- 0; function() n <<- n + 1 })")) {
    pkg_dir <- make_swap_package(c(swap_code, state))
    for (mode in session_modes) {
      pool <- new_session_pool(mode, pkg_dir, "pkgload")
      # A fork discards this state.
      expect_identical(run_body(pool, list(), body)$on_base, mode == "fork")
      expect_identical(pool$swap, mode == "fork")
      close_session_pool(pool)
    }
    unlink(dirname(pkg_dir), recursive = TRUE)
  }
})

test_that("isolate = TRUE loads each mutant", {
  framework <- test_framework("testthat")
  expect_false(resolve_session_pool("reuse", framework, "pkg", isolate = TRUE)$swap)
  expect_true(resolve_session_pool("reuse", framework, "pkg")$swap)
})
