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
#'   `file` (absolute path), `start`, `end`, and `deleted`. Rows with
#'   `deleted = TRUE` mark where lines were removed, between `start` and the
#'   next line; only `changes_scope = "functions"` uses them.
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
  deletion_files <- character()
  deletions <- integer()
  # A run of removed lines that no added line replaces is a pure deletion,
  # recorded as the line before the gap.
  pending <- NA_integer_
  flush_deletion <- function() {
    if (!is.na(pending) && !is.null(file) && pending >= 1L) {
      deletion_files <<- c(deletion_files, file)
      deletions <<- c(deletions, pending)
    }
    pending <<- NA_integer_
  }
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
        pending <- NA_integer_
        if (!is.null(file)) {
          files <- c(files, file)
          changed <- c(changed, new_line)
        }
        new_line <- new_line + 1L
        new_left <- new_left - 1L
      } else if (first == "-") {
        if (is.na(pending)) pending <- new_line - 1L
        old_left <- old_left - 1L
      } else if (first == " " || first == "") {
        flush_deletion()
        new_line <- new_line + 1L
        new_left <- new_left - 1L
        old_left <- old_left - 1L
      }
      if (old_left <= 0L && new_left <= 0L) flush_deletion()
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
        new_left <- if (nzchar(m[6])) as.integer(m[6]) else 1L
        # With no new lines, the start is the line before the gap, not after.
        new_line <- as.integer(m[4]) + (new_left == 0L)
      }
    }
  }
  ranges <- lines_to_ranges(files, changed)
  points <- unique(data.frame(file = deletion_files, line = deletions, stringsAsFactors = FALSE))
  rbind(ranges, data.frame(
    file = points$file, start = points$line, end = points$line,
    deleted = rep(TRUE, nrow(points)), stringsAsFactors = FALSE
  ))
}

# Path of a "--- " or "+++ " header line, without the timestamp `diff -u` adds
# after a tab. git quotes unusual paths C-style; the literal is parsed, never
# evaluated.
diff_path <- function(line) {
  unquote_git_path(sub("\t.*$", "", substring(line, 5L)))
}

unquote_git_path <- function(path) {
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
    return(data.frame(file = character(), start = integer(), end = integer(),
      deleted = logical()))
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
    deleted = FALSE,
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
  deleted <- if ("deleted" %in% names(changes)) as.logical(changes$deleted) else FALSE
  data.frame(
    file = normalizePath(file, mustWork = FALSE),
    start = start,
    end = end,
    deleted = !is.na(deleted) & deleted,
    stringsAsFactors = FALSE
  )
}

# Rows of `changes` for `src_file`. Deletion points only count for functions.
file_changes <- function(changes, src_file, scope) {
  rows <- changes[changes$file == normalizePath(src_file, mustWork = FALSE), , drop = FALSE]
  if (scope == "lines") rows[!rows$deleted, , drop = FALSE] else rows
}

# Lines whose mutants are kept. For functions, the changed lines are extended
# to the top-level expressions they touch; a deletion touches one only when it
# is strictly inside it, so removing a whole function does not touch its
# neighbours.
lines_in_scope <- function(rows, parsed, scope) {
  changed <- rows[!rows$deleted, , drop = FALSE]
  lines <- as.integer(unlist(Map(seq.int, changed$start, changed$end), use.names = FALSE))
  if (scope == "lines") {
    return(unique(lines))
  }
  gaps <- rows$start[rows$deleted]
  srcrefs <- attr(parsed, "srcref")
  touched <- vapply(srcrefs, function(sr) {
    any(lines >= sr[1] & lines <= sr[3]) || any(gaps >= sr[1] & gaps < sr[3])
  }, logical(1))
  expanded <- lapply(srcrefs[touched], function(sr) seq.int(sr[1], sr[3]))
  unique(c(lines, as.integer(unlist(expanded))))
}

overlaps_lines <- function(start_line, end_line, lines) {
  if (length(start_line) == 0L || length(end_line) == 0L ||
    is.na(start_line[1]) || is.na(end_line[1])) {
    return(FALSE)
  }
  any(lines >= start_line[1] & lines <= end_line[1])
}

#' Changed Lines from git
#'
#' Runs `git diff` and returns the lines it adds or modifies, for the `changes`
#' argument of [mutate_package()] and [mutate_file()]. By default, compares the
#' last commit with the working tree, staged and unstaged changes alike, and
#' counts untracked `.R` files as changed in full.
#'
#' The line numbers must match the files that will be mutated, so when `to` is
#' a commit, the changed `.R` files in the working tree must be as in `to`;
#' otherwise `git_changes()` raises an error. The same holds with
#' `staged = TRUE`: the changed `.R` files must have no unstaged changes.
#'
#' @param from Commit, branch, or tag to compare from.
#' @param to Commit, branch, or tag to compare to, or `NULL` (the default) for
#'   the working tree.
#' @param since Branch to compare with instead of `from`: the changes in the
#'   working tree since the current branch forked from it (their merge base),
#'   as in a pull request. Cannot be combined with `from` or `to`.
#' @param staged If `TRUE`, only the staged changes (compared with `from`).
#' @param ignore_whitespace If `TRUE`, ignore changes in whitespace only.
#' @param dir A directory inside the git repository.
#'
#' @return A data frame as returned by [diff_changes()].
#'
#' @examples
#' \dontrun{
#' # Uncommitted changes
#' mutate_package("mypkg", changes = git_changes(dir = "mypkg"))
#' # Changes of the current branch
#' mutate_package("mypkg", changes = git_changes(since = "main", dir = "mypkg"))
#' }
#'
#' @export
git_changes <- function(from = "HEAD", to = NULL, since = NULL, staged = FALSE,
                        ignore_whitespace = FALSE, dir = ".") {
  if (!is.null(since) && !missing(from)) {
    stop("Use either `from` or `since`, not both.", call. = FALSE)
  }
  if (!is.null(since) && !is.null(to)) {
    stop("`since` compares with the working tree: leave `to` NULL.", call. = FALSE)
  }
  if (isTRUE(staged) && !is.null(to)) {
    stop("`staged = TRUE` compares with the index: leave `to` NULL.", call. = FALSE)
  }
  # Paths in git's output are relative to the repository root, and running
  # there makes the diff.relative setting harmless.
  root <- git_output(dir, c("rev-parse", "--show-toplevel"))
  if (!is.null(since)) {
    from <- git_output(root, c("merge-base", since, "HEAD"))
  }

  # Fixed prefixes, no external diff tool and no color, whatever the user's
  # git configuration.
  diff <- git_output(root, c(
    "diff", "--no-color", "--no-ext-diff", "--src-prefix=a/", "--dst-prefix=b/",
    "-M", "-U0", if (isTRUE(ignore_whitespace)) "-w", if (isTRUE(staged)) "--cached",
    from, to, "--"
  ))
  changes <- parse_unified_diff(strsplit(diff, "\n", fixed = TRUE)[[1]])

  r_files <- unique(changes$file[grepl("\\.[Rr]$", changes$file)])
  if (length(r_files) > 0 && (!is.null(to) || isTRUE(staged))) {
    against <- if (isTRUE(staged)) character() else to
    status <- git_run(root, c("diff", "--quiet", "--no-ext-diff", against, "--", r_files))$status
    if (status != 0L) {
      stop(
        if (isTRUE(staged)) {
          "Some changed .R files have unstaged changes, so the staged line numbers would not match the files: stage them, or use staged = FALSE."
        } else {
          sprintf("The working tree differs from %s in changed .R files, so the line numbers would not match the files: check out %s, or leave `to` NULL to compare with the working tree.", to, to)
        },
        call. = FALSE
      )
    }
  }

  if (is.null(to) && !isTRUE(staged)) {
    untracked <- git_output(root, c("ls-files", "--others", "--exclude-standard"))
    untracked <- vapply(strsplit(untracked, "\n", fixed = TRUE)[[1]], unquote_git_path, "",
      USE.NAMES = FALSE)
    untracked <- untracked[grepl("\\.[Rr]$", untracked)]
    n_lines <- vapply(file.path(root, untracked),
      function(f) length(readLines(f, warn = FALSE)), integer(1), USE.NAMES = FALSE)
    keep <- n_lines > 0
    changes <- rbind(changes, data.frame(
      file = untracked[keep], start = rep(1L, sum(keep)), end = n_lines[keep],
      deleted = rep(FALSE, sum(keep)), stringsAsFactors = FALSE
    ))
  }

  changes$file <- normalizePath(file.path(root, changes$file), mustWork = FALSE)
  rownames(changes) <- NULL
  changes
}

git_run <- function(dir, args) {
  env <- Sys.getenv()
  env[["GIT_LITERAL_PATHSPECS"]] <- "1"
  tryCatch(
    processx::run("git", args, wd = dir, env = env, error_on_status = FALSE,
      encoding = "UTF-8"),
    error = function(e) {
      stop("Could not run git: ", conditionMessage(e), call. = FALSE)
    }
  )
}

git_output <- function(dir, args) {
  res <- git_run(dir, args)
  if (res$status != 0L) {
    stop(sprintf("git %s failed: %s", args[1], trimws(res$stderr)), call. = FALSE)
  }
  sub("\n$", "", res$stdout)
}
