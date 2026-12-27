# --- Running only the selected test blocks (per_test coverage backend) --------
# A per_test token "<file token>@<line>" selects the top-level test_that(),
# describe() or it() call starting at that line of a testthat file. A mutant's
# copy of such a file keeps its other top-level code and the selected calls; the
# other calls are blanked, so line numbers do not change. This assumes that a
# test block does not depend on what earlier blocks did.

is_test_block_call <- function(expr) {
  if (!is.call(expr)) {
    return(FALSE)
  }
  head <- expr[[1L]]
  if (is.call(head) && as.character(head[[1L]]) %in% c("::", ":::") &&
    identical(head[[2L]], as.name("testthat"))) {
    head <- head[[3L]]
  }
  is.name(head) && as.character(head) %in% c("test_that", "describe", "it")
}

# The lines and top-level expressions of a test file, or NULL if it does not parse.
parse_test_blocks <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  exprs <- tryCatch(
    parse(text = lines, keep.source = TRUE, srcfile = srcfilecopy(path, lines)),
    error = function(e) NULL
  )
  if (is.null(exprs)) {
    return(NULL)
  }
  refs <- attr(exprs, "srcref")
  list(
    lines = lines,
    first = vapply(refs, function(r) r[[1L]], integer(1)),
    last = vapply(refs, function(r) r[[3L]], integer(1)),
    is_test = vapply(exprs, is_test_block_call, logical(1))
  )
}

# TRUE if each of `block_lines` starts a top-level test call. Otherwise (e.g. a
# test_that() inside a loop) the file has to run whole.
test_blocks_selectable <- function(blocks, block_lines) {
  !is.null(blocks) && all(block_lines %in% blocks$first[blocks$is_test])
}

# The lines of the file with the test calls not starting at `block_lines`
# blanked. A call sharing a line with another expression is kept.
reduce_test_file <- function(blocks, block_lines) {
  lines <- blocks$lines
  n <- length(blocks$first)
  for (i in which(blocks$is_test & !(blocks$first %in% block_lines))) {
    shared <- (i > 1L && blocks$last[[i - 1L]] == blocks$first[[i]]) ||
      (i < n && blocks$first[[i + 1L]] == blocks$last[[i]])
    if (!shared) {
      lines[blocks$first[[i]]:blocks$last[[i]]] <- ""
    }
  }
  lines
}

# The block lines to keep per test file name, for the files of the selected
# `tokens` that can run reduced. A bare file token (code outside the blocks)
# makes its file run whole. `parsed` caches parse_test_blocks() by file name.
select_test_blocks <- function(tokens, file_tokens, test_dir, parsed) {
  if (!any(grepl("@[0-9]+$", tokens))) {
    return(list())
  }
  names_by_token <- test_file_names_by_token(test_dir)
  selection <- list()
  for (token in file_tokens) {
    name <- names_by_token[[token]]
    file_selection <- tokens[test_token_file(tokens) == token]
    if (is.null(name) || !all(grepl("@[0-9]+$", file_selection))) {
      next
    }
    block_lines <- sort(unique(as.integer(sub(".*@", "", file_selection))))
    if (!exists(name, envir = parsed, inherits = FALSE)) {
      assign(name, parse_test_blocks(file.path(test_dir, name)), envir = parsed)
    }
    if (test_blocks_selectable(get(name, envir = parsed), block_lines)) {
      selection[[name]] <- block_lines
    }
  }
  selection
}

# Test file names keyed by their token, as invert_perfile_capture() makes them.
test_file_names_by_token <- function(test_dir) {
  files <- list.files(test_dir, pattern = "^test.*\\.[rR]$")
  structure(as.list(files), names = sub("^test[-_]?(.*)\\.[rR]$", "\\1", files))
}

# Replace the selected test files of a mutant's copy by their reduced version.
# The copy's test files are copies, not links (mirror_tests_isolating_snapshots),
# but the reduced file still replaces the file by a rename, which can never write
# through a link to the source package. (unlink() cannot remove a file symlink on
# Windows.)
write_reduced_test_files <- function(pkg_path, test_blocks) {
  for (name in names(test_blocks)) {
    path <- file.path(pkg_path, "tests", "testthat", name)
    blocks <- parse_test_blocks(path)
    if (!test_blocks_selectable(blocks, test_blocks[[name]])) {
      next
    }
    reduced <- tempfile("reduced_", tmpdir = dirname(path), fileext = ".R")
    writeLines(reduce_test_file(blocks, test_blocks[[name]]), reduced, useBytes = TRUE)
    if (!file.rename(reduced, path)) {
      unlink(reduced)
      stop(sprintf("Could not write the reduced test file '%s'.", path), call. = FALSE)
    }
  }
  invisible(NULL)
}
