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
# makes its file run whole. `names_by_token` comes from test_file_names_by_token()
# and `parsed` caches parse_test_blocks() by file name.
select_test_blocks <- function(tokens, file_tokens, test_dir, names_by_token, parsed) {
  if (!any(grepl("@[0-9]+$", tokens))) {
    return(list())
  }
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

# Cost-aware test case prioritization: split the selected tests into a first
# stage, the cheapest ones adding up to at most `share` of their total duration,
# and a second stage with the rest, run only if the first one passes. The units
# are the blocks of the files in `test_blocks` and the other files as a whole.
# Units without a recorded duration go to the second stage. Returns the stages
# (`tokens`: the files to run, `test_blocks`) and the expected cost of all tests.
prioritize_tests <- function(file_tokens, test_blocks, names_by_token, durations,
                             share = 0.2) {
  if (is.null(durations)) {
    return(list(stages = list(list(tokens = file_tokens, test_blocks = test_blocks)),
                cost = NA_real_))
  }
  units <- do.call(rbind, lapply(file_tokens, function(token) {
    name <- names_by_token[[token]]
    lines <- if (is.null(name)) NULL else test_blocks[[name]]
    if (length(lines) > 0L) {
      cost <- unname(durations[paste0(token, "@", lines)])
      data.frame(token = token, name = name, line = lines, cost = cost)
    } else {
      cost <- sum(durations[test_token_file(names(durations)) == token])
      data.frame(token = token, name = NA_character_, line = NA_integer_, cost = cost)
    }
  }))
  units$cost[is.na(units$cost)] <- Inf
  known <- is.finite(units$cost)
  ranked <- order(units$cost)
  budget <- share * sum(units$cost[known])
  first <- logical(nrow(units))
  first[ranked] <- known[ranked] & cumsum(ifelse(known, units$cost, 0)[ranked]) <= budget
  stage <- function(keep) {
    blocks <- units[keep & !is.na(units$line), ]
    list(
      tokens = unique(units$token[keep]),
      test_blocks = if (nrow(blocks) > 0L) lapply(split(blocks$line, blocks$name), sort) else list()
    )
  }
  stages <- if (any(first) && !all(first)) {
    list(stage(first), stage(!first))
  } else {
    list(list(tokens = file_tokens, test_blocks = test_blocks))
  }
  list(stages = stages, cost = sum(units$cost))
}

# The reduced lines of the test files of a mutant's copy, by file name.
reduced_test_lines <- function(pkg_path, test_blocks) {
  files <- list()
  for (name in names(test_blocks)) {
    blocks <- parse_test_blocks(file.path(pkg_path, "tests", "testthat", name))
    if (test_blocks_selectable(blocks, test_blocks[[name]])) {
      files[[name]] <- reduce_test_file(blocks, test_blocks[[name]])
    }
  }
  files
}

# Replace test files of a mutant's copy (`files`: lines by file name). The copy's
# test files are copies, not links (mirror_tests_isolating_snapshots), but the
# new file still replaces the old one by a rename, which can never write through
# a link to the source package. (unlink() cannot remove a file symlink on
# Windows.) The second stage of a test run does the same in its subprocess.
write_test_files <- function(pkg_path, files) {
  for (name in names(files)) {
    path <- file.path(pkg_path, "tests", "testthat", name)
    reduced <- tempfile("reduced_", tmpdir = dirname(path), fileext = ".R")
    writeLines(files[[name]], reduced, useBytes = TRUE)
    if (!file.rename(reduced, path)) {
      unlink(reduced)
      stop(sprintf("Could not write the reduced test file '%s'.", path), call. = FALSE)
    }
  }
  invisible(NULL)
}
