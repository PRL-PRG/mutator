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

# The functions that can be replaced.
swappable <- function(pkg_dir) {
  analysis <- analyze_loading(pkg_dir)
  functions <- which(vapply(analysis$nodes, function(node) node$kind == "function", NA))
  analysis$names[Filter(function(i) !is.null(nodes_to_evaluate(analysis, i)), functions)]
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
  expect_identical(swappable(pkg_dir), c("add", "print.swapped"))

  write("Encoding: latin1", file.path(pkg_dir, "DESCRIPTION"), append = TRUE)
  expect_null(analyze_loading(pkg_dir))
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
  expect_identical(swappable(pkg_dir), "as.character.later")
})

test_that("a mutant is swapped if it changes one swappable function", {
  pkg_dir <- make_swap_package()
  on.exit(unlink(dirname(pkg_dir), recursive = TRUE))
  analysis <- analyze_loading(pkg_dir)
  swap <- function(from, to) find_swap(analysis, make_mutant(pkg_dir, from, to, parent.frame(2L)))
  steps <- swap("x + y", "x - y")
  expect_length(steps, 1L)
  expect_identical(steps[[1L]][c("kind", "name", "index")], list(kind = "function", name = "add", index = 1L))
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
  analysis <- analyze_loading(pkg_dir)
  add <- find_swap(analysis, make_mutant(pkg_dir, "x + y", "x - y"))
  method <- find_swap(analysis, make_mutant(pkg_dir, "'original'", "'mutant'"))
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

definition_code <- c(
  "limit <- 1",
  "triple_side <- function(x) 3 * x@side",
  "check <- function(x) x > limit",
  "Base <- R6::R6Class('Base', public = list(value = function() 1))",
  "Child <- R6::R6Class('Child', inherit = Base, public = list(twice = function() {",
  "  stopifnot(check(5))",
  "  2 * self$value()",
  "}))",
  "counter <- local({ step <- 1; function(x) x + step })",
  "made <- counter(10)",
  "more <- list(made, 0)",
  "late <- function() more[[1]]",
  "setClass('Shape', representation(side = 'numeric'))",
  "setGeneric('area', function(x) standardGeneric('area'))",
  "setMethod('area', 'Shape', function(x) x@side^2)",
  "setMethod('length', 'Shape', function(x) 3L)",
  "shape <- function() methods::new('Shape', side = 3)",
  "triple <- function(x) 3 * x",
  "times3 <- triple",
  "three <- times3",
  "setMethod('rev', 'Shape', triple_side)",
  "registry <- new.env()",
  "assign('a', 1, envir = registry)",
  ".onLoad <- function(libname, pkgname) hook_value",
  "hook_value <- 1 + 1"
)

make_definition_package <- function() {
  pkg_dir <- make_swap_package(definition_code)
  write("Imports: R6, methods", file.path(pkg_dir, "DESCRIPTION"), append = TRUE)
  writeLines(c(
    "import(methods)", "exportPattern('^[a-zA-Z]')", "exportClasses(Shape)",
    "exportMethods(area, length, rev)"
  ), file.path(pkg_dir, "NAMESPACE"))
  pkg_dir
}

test_that("a changed definition is evaluated again with those computed from it", {
  pkg_dir <- make_definition_package()
  on.exit(unlink(dirname(pkg_dir), recursive = TRUE))
  analysis <- analyze_loading(pkg_dir)
  swap <- function(from, to) {
    steps <- find_swap(analysis, make_mutant(pkg_dir, from, to, parent.frame(2L)))
    vapply(steps, function(step) if (is.na(step$name)) step$kind else step$name, "")
  }
  none <- character()
  expect_identical(swap("function() 1", "function() 0"), "Base")
  # Only the methods of a class use this function.
  expect_identical(swap("x > limit", "x < limit"), "check")
  expect_identical(swap("x + step", "x - step"), c("counter", "made", "more"))
  expect_identical(swap("list(made, 0)", "list(made, 1)"), "more")
  expect_identical(swap("side^2", "side^3"), "method")
  # With its copies.
  expect_identical(swap("triple <- function(x) 3 *", "triple <- function(x) 3 +"), c("triple", "times3", "three"))
  expect_identical(swap("3 * x@side", "3 + x@side"), c("triple_side", "method"))
  # Used by code with side effects, or by a hook.
  expect_length(swap("new.env()", "NULL"), 0L)
  expect_length(swap("1 + 1", "1 - 1"), 0L)
  expect_length(swap("representation(side", "representation(other"), 0L)
})

test_that("files load in the order of the Collate field", {
  pkg_dir <- make_swap_package()
  on.exit(unlink(dirname(pkg_dir), recursive = TRUE))
  for (name in c("a.R", "B.R")) writeLines("", file.path(pkg_dir, "R", name))
  order <- function(collate) basename(r_files_in_load_order(pkg_dir, collate))
  expect_identical(order(NA), c("B.R", "a.R", "code.R"))
  expect_identical(order("'code.R'\n'a.R' 'B.R'"), c("code.R", "a.R", "B.R"))
})

test_that("a fork uses the definitions of the mutant, a reused session loads it", {
  skip_if_not_installed("R6")
  skip_on_os("windows")
  pkg_dir <- make_definition_package()
  on.exit(unlink(dirname(pkg_dir), recursive = TRUE))
  analysis <- analyze_loading(pkg_dir)
  body <- function(pkg, preloaded = FALSE, not_cran) {
    if (!preloaded) pkgload::load_all(pkg, quiet = TRUE)
    list(
      get("Child")$new()$twice(), get("late")(), get("area")(get("shape")()),
      length(get("shape")()), ls(globalenv(), all.names = TRUE),
      get("three")(2), rev(get("shape")())
    )
  }
  changes <- list(
    list("function() 1)", "function() 5)", list(10, 11, 9, 3L, character(), 6, 9)),
    list("x + step", "x - step", list(2, 9, 9, 3L, character(), 6, 9)),
    list("side^2", "side^3", list(2, 11, 27, 3L, character(), 6, 9)),
    list("3 * x@side", "4 * x@side", list(2, 11, 9, 3L, character(), 6, 12)),
    list("triple <- function(x) 3", "triple <- function(x) 4", list(2, 11, 9, 3L, character(), 8, 9)),
    list("3L", "4L", list(2, 11, 9, 4L, character(), 6, 9))
  )
  for (mode in session_modes) {
    pool <- new_session_pool(mode, pkg_dir, "pkgload")
    for (change in changes) {
      mutant <- make_mutant(pkg_dir, change[[1L]], change[[2L]])
      result <- run_body(pool, find_swap(analysis, mutant), body, list(pkg = mutant$pkg))
      expect_identical(result, list(value = change[[3L]], on_base = mode == "fork"))
    }
    close_session_pool(pool)
  }
})

test_that("a definition does not see what the package defines after it", {
  skip_on_os("windows")
  pkg_dir <- make_swap_package(c(
    "first <- 1",
    "parts <- local({ helper <- function() 1; list(helper = helper) })",
    "helper <- parts$helper",
    "if (TRUE) hidden <- 2"
  ))
  on.exit(unlink(dirname(pkg_dir), recursive = TRUE))
  writeLines("export(helper)", file.path(pkg_dir, "NAMESPACE"))
  analysis <- analyze_loading(pkg_dir)
  pool <- new_session_pool("fork", pkg_dir, "pkgload")
  on.exit(close_session_pool(pool), add = TRUE)
  body <- function(preloaded = FALSE, not_cran) preloaded && is.function(get("helper"))
  on_base <- function(from, to) {
    mutant <- make_mutant(pkg_dir, from, to, parent.frame(2L))
    run_body(pool, find_swap(analysis, mutant), body)$on_base
  }
  expect_true(on_base("function() 1", "function() first"))
  # Loading these mutants fails.
  expect_false(on_base("helper <- function() 1; ", ""))
  expect_false(on_base("list(helper = helper)", "list(helper = hidden)"))
})
