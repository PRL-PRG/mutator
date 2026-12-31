# --- Functions that covr < 4.1.0 cannot follow --------------------------------
# Older versions of covr only instrument the functions bound in the namespace (and
# S4, RC and R6 methods). The copies kept in a local() environment, a list or a
# closure are not, so a test that reaches a function through one of them is missing
# from the coverage map, and selecting tests for its mutants could miss the test
# that kills them.

covr_follows_nested_functions <- function() {
  utils::packageVersion("covr") >= "4.1.0"
}

call_name <- function(expr) {
  if (!is.call(expr)) {
    return("")
  }
  head <- expr[[1L]]
  if (is.call(head) && as.character(head[[1L]])[[1L]] %in% c("::", ":::", "$")) {
    head <- head[[3L]]
  }
  if (is.symbol(head)) as.character(head) else ""
}

# covr instruments the methods these define.
covr_traced_definitions <- c(
  "setMethod", "setReplaceMethod", "setGeneric", "setRefClass", "methods", "R6Class"
)

# The parts of a call, without the empty arguments of e.g. x[, 1].
call_parts <- function(expr) {
  parts <- as.list(expr)
  parts[!vapply(parts, identical, logical(1), quote(expr = ))]
}

contains_function <- function(expr) {
  if (!is.call(expr)) {
    return(FALSE)
  }
  identical(expr[[1L]], quote(`function`)) ||
    any(vapply(call_parts(expr), contains_function, logical(1)))
}

# The names `expr` uses as values and those it calls. Only the former can store a
# function, but calling a function factory stores the functions it creates.
used_names <- function(expr) {
  values <- character()
  calls <- character()
  walk <- function(x) {
    if (is.symbol(x)) {
      values <<- c(values, as.character(x))
    } else if (is.call(x)) {
      if (is.symbol(x[[1L]])) {
        calls <<- c(calls, as.character(x[[1L]]))
      } else {
        walk(x[[1L]])
      }
      for (arg in call_parts(x)[-1L]) {
        walk(arg)
      }
    }
  }
  walk(expr)
  list(values = unique(values), calls = unique(calls))
}

# The line ranges, by source file, of the functions of the package that may be
# reached through a copy covr does not instrument.
untraced_function_ranges <- function(r_files) {
  plain <- list()
  other <- list()
  for (path in r_files) {
    exprs <- tryCatch(parse(path, keep.source = TRUE), error = function(e) NULL)
    refs <- attr(exprs, "srcref")
    for (i in seq_along(exprs)) {
      expr <- exprs[[i]]
      item <- list(
        file = basename(path), first = refs[[i]][[1L]], last = refs[[i]][[3L]], expr = expr
      )
      assigns <- call_name(expr) %in% c("<-", "=") && length(expr) == 3L
      if (assigns && (is.symbol(expr[[2L]]) || is.character(expr[[2L]])) &&
        identical(call_name(expr[[3L]]), "function")) {
        item$name <- as.character(expr[[2L]])
        item$is_factory <- contains_function(expr[[3L]][[3L]])
        plain <- c(plain, list(item))
      } else {
        value <- if (assigns) expr[[3L]] else expr
        if (!call_name(value) %in% covr_traced_definitions) {
          other <- c(other, list(item))
        }
      }
    }
  }

  used <- lapply(other, function(item) used_names(item$expr))
  values <- unlist(lapply(used, `[[`, "values"))
  calls <- unlist(lapply(used, `[[`, "calls"))
  untraced <- c(
    Filter(function(item) contains_function(item$expr), other),
    Filter(function(item) {
      item$name %in% values || (item$is_factory && item$name %in% calls)
    }, plain)
  )
  lapply(untraced, `[`, c("file", "first", "last"))
}

# Make select_test_files() run the full suite for the mutants of these functions.
mark_untraced_functions <- function(coverage_map, pkg_dir) {
  r_files <- list.files(file.path(pkg_dir, "R"), "\\.[rRsSq]$", full.names = TRUE)
  ranges <- untraced_function_ranges(r_files)
  for (range in ranges) {
    record <- list(
      first = range$first, last = range$last, tests = character(), ambiguous = TRUE
    )
    coverage_map$by_file[[range$file]] <- c(coverage_map$by_file[[range$file]], list(record))
  }
  if (length(ranges) > 0L) {
    message(sprintf(
      paste0(
        "covr %s cannot tell which tests reach %d definition%s (functions inside ",
        "local(), lists, environments or closures); their mutants run the full ",
        "test suite. Update covr to 4.1.0 or later to avoid this."
      ),
      utils::packageVersion("covr"), length(ranges), if (length(ranges) == 1L) "" else "s"
    ))
  }
  coverage_map
}
