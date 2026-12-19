#' Changed Lines from a Unified Diff
#'
#' Reads a unified diff, such as the output of `git diff`, `diff -u`, or a
#' pull request's patch, and returns the lines it adds or modifies, for the
#' `changes` argument of [mutate_package()] and [mutate_file()].
#'
#' Only added and modified lines count: removed lines no longer exist in the
#' new files, and context lines did not change. Deleted and binary files are
#' ignored. Line numbers refer to the new side of the diff, so they must match
#' the files that will be mutated.
#'
#' @param diff Path to a diff file, or the diff itself as a character vector
#'   (one or more lines).
#' @param root Directory the paths in the diff are relative to, typically the
#'   repository root where the diff was made. Defaults to the working directory.
#'
#' @return A data frame with one row per range of changed lines, and columns
#'   `file` (absolute path), `start`, and `end`.
#'
#' @examples
#' patch <- c(
#'   "--- a/R/add.R",
#'   "+++ b/R/add.R",
#'   "@@ -1,2 +1,3 @@",
#'   " add <- function(x, y) {",
#'   "+  stopifnot(is.numeric(x))",
#'   "   x + y"
#' )
#' diff_changes(patch, root = "mypkg")
#'
#' @export
diff_changes <- function(diff, root = ".") {
  if (!is.character(diff)) {
    stop("`diff` must be a file path or the diff text.", call. = FALSE)
  }
  lines <- if (length(diff) == 1L && !grepl("\n", diff) && file.exists(diff)) {
    readLines(diff, warn = FALSE)
  } else {
    unlist(strsplit(diff, "\r?\n"))
  }
  lines <- sub("\r$", "", lines)
  ranges <- parse_unified_diff(lines)
  if (nrow(ranges) > 0) {
    ranges$file <- normalizePath(file.path(root, ranges$file), mustWork = FALSE)
  }
  ranges
}

# New-side changed lines of a unified diff, as ranges with diff-relative paths.
# Hunk bodies are delimited by the line counts in their "@@" header, so a body
# line such as "--- x" (a removed "-- x") is not taken for a file header.
parse_unified_diff <- function(lines) {
  files <- character()
  changed <- integer()
  file <- NULL
  git_prefixed <- FALSE
  old_prefixed <- FALSE
  new_line <- 0L
  old_left <- 0L
  new_left <- 0L

  for (line in lines) {
    if (old_left > 0L || new_left > 0L) {
      first <- substr(line, 1L, 1L)
      if (first == "+") {
        if (!is.null(file)) {
          files <- c(files, file)
          changed <- c(changed, new_line)
        }
        new_line <- new_line + 1L
        new_left <- new_left - 1L
      } else if (first == "-") {
        old_left <- old_left - 1L
      } else if (first == " " || first == "") {
        new_line <- new_line + 1L
        new_left <- new_left - 1L
        old_left <- old_left - 1L
      }
    } else if (startsWith(line, "diff --git ")) {
      git_prefixed <- startsWith(line, "diff --git a/")
    } else if (startsWith(line, "--- ")) {
      old <- diff_path(line)
      # A new file's old side is /dev/null, so rely on git's header there.
      old_prefixed <- startsWith(old, "a/") || (old == "/dev/null" && git_prefixed)
    } else if (startsWith(line, "+++ ")) {
      file <- diff_path(line)
      if (identical(file, "/dev/null")) {
        file <- NULL
      } else if (old_prefixed && startsWith(file, "b/")) {
        file <- substring(file, 3L)
      }
    } else if (startsWith(line, "@@ ")) {
      m <- regmatches(line, regexec("^@@ -[0-9]+(,([0-9]+))? \\+([0-9]+)(,([0-9]+))? @@", line))[[1]]
      if (length(m) == 6L) {
        old_left <- if (nzchar(m[3])) as.integer(m[3]) else 1L
        new_line <- as.integer(m[4])
        new_left <- if (nzchar(m[6])) as.integer(m[6]) else 1L
      }
    }
  }
  lines_to_ranges(files, changed)
}

# Path of a "--- " or "+++ " header line, without the timestamp `diff -u` adds
# after a tab. git quotes unusual paths C-style; the literal is parsed, never
# evaluated.
diff_path <- function(line) {
  path <- sub("\t.*$", "", substring(line, 5L))
  if (grepl('^".*"$', path)) {
    literal <- tryCatch(parse(text = path, keep.source = FALSE), error = function(e) NULL)
    if (length(literal) == 1L && is.character(literal[[1]]) && length(literal[[1]]) == 1L) {
      path <- literal[[1]]
      Encoding(path) <- "UTF-8"
    }
  }
  path
}

lines_to_ranges <- function(files, lines) {
  if (length(lines) == 0L) {
    return(data.frame(file = character(), start = integer(), end = integer()))
  }
  order_idx <- order(files, lines)
  files <- files[order_idx]
  lines <- lines[order_idx]
  new_range <- c(TRUE, files[-1] != files[-length(files)] | diff(lines) > 1L)
  group <- cumsum(new_range)
  data.frame(
    file = files[new_range],
    start = as.integer(lines[new_range]),
    end = as.integer(tapply(lines, group, max)),
    stringsAsFactors = FALSE
  )
}

# Validate a `changes` data frame and make its paths absolute, resolving
# relative ones against `base_dir`.
normalize_changes <- function(changes, base_dir) {
  if (is.null(changes)) {
    return(NULL)
  }
  if (!is.data.frame(changes) || !all(c("file", "start", "end") %in% names(changes))) {
    stop("`changes` must be NULL or a data frame with columns file, start, and end.",
      call. = FALSE)
  }
  start <- suppressWarnings(as.integer(changes$start))
  end <- suppressWarnings(as.integer(changes$end))
  if (anyNA(start) || anyNA(end) || any(start < 1L) || any(end < start)) {
    stop("`changes` must have whole line numbers with 1 <= start <= end.", call. = FALSE)
  }
  file <- as.character(changes$file)
  relative <- !grepl("^(/|~|[A-Za-z]:[/\\\\]|\\\\\\\\)", file)
  file[relative] <- file.path(base_dir, file[relative])
  data.frame(
    file = normalizePath(file, mustWork = FALSE),
    start = start,
    end = end,
    stringsAsFactors = FALSE
  )
}

changed_lines_of <- function(changes, src_file) {
  rows <- changes[changes$file == normalizePath(src_file, mustWork = FALSE), , drop = FALSE]
  unique(unlist(Map(seq.int, rows$start, rows$end), use.names = FALSE))
}

overlaps_lines <- function(start_line, end_line, lines) {
  if (length(start_line) == 0L || length(end_line) == 0L ||
    is.na(start_line[1]) || is.na(end_line[1])) {
    return(FALSE)
  }
  any(lines >= start_line[1] & lines <= end_line[1])
}
