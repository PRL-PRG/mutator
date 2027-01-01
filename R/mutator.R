# Utility: delete individual lines to create "string-deletion" mutants
delete_line_mutants <- function(src_file,
                                out_dir,
                                file_base = NULL,
                                max_del = 5,
                                start_idx = 1,
                                exclude_lines = integer(),
                                only_lines = NULL) {
  if (is.null(file_base)) file_base <- basename(src_file)
  if (length(max_del) == 1L && !is.na(max_del) && max_del <= 0) {
    return(list())
  }

  lines <- readLines(src_file)

  # Filter out empty lines and comment lines
  non_empty <- which(nzchar(lines))
  non_comment <- which(!grepl("^\\s*#", lines))

  valid_lines <- intersect(non_empty, non_comment)

  # Drop any lines inside a `# mutator:ignore-*` region (line-precise here, since
  # line-deletion mutants are addressed by exact line index).
  if (length(exclude_lines) > 0) {
    valid_lines <- setdiff(valid_lines, as.integer(exclude_lines))
  }
  if (!is.null(only_lines)) {
    valid_lines <- intersect(valid_lines, as.integer(only_lines))
    if (length(valid_lines) == 0) {
      return(list())
    }
  }

  count <- min(max_del, length(valid_lines))
  if (length(valid_lines) == 0) {
    warning("No valid lines to delete (all lines are empty or comments).")
    return(list())
  }

  mutants <- list()
  candidate_lines <- valid_lines[sample.int(length(valid_lines))]
  for (idx in candidate_lines) {
    if (length(mutants) >= count) {
      break
    }

    out_file <- file.path(out_dir, sprintf("%s_%03d.R", file_base, start_idx + length(mutants)))
    writeLines(lines[-idx], out_file)
    if (inherits(try(parse(out_file), silent = TRUE), "try-error")) {
      unlink(out_file)
      next
    }

    deleted_text <- lines[idx]
    if (length(deleted_text) == 0 || is.na(deleted_text) || !nzchar(deleted_text)) {
      deleted_text <- NA_character_
    }

    mutants[[length(mutants) + 1L]] <- list(
      path = out_file,
      info = list(
        start_line = as.integer(idx),
        start_col = 1L,
        end_line = as.integer(idx),
        end_col = 1L,
        original_symbol = deleted_text,
        new_symbol = NA_character_,
        file_path = normalizePath(src_file, mustWork = FALSE),
        mutation_type = "line_deletion",
        deleted_line = as.integer(idx),
        operator_id = "line_delete"
      )
    )
  }
  mutants
}

# One string per top-level expression, as written to the mutant file.
deparse_exprs <- function(exprs) {
  vapply(exprs, function(x) {
    if (!is.language(x)) "" else paste(deparse(x), collapse = "\n")
  }, character(1))
}

# skipped: list(no_op = , duplicate = , trivial = ), the operator ids of the
# no-op and duplicate mutants and the rule ids of the trivially equivalent ones.
report_skipped_mutants <- function(skipped, file_name) {
  labels <- c(no_op = "no-op", duplicate = "duplicate", trivial = "trivially equivalent")
  for (reason in names(skipped)) {
    ids <- skipped[[reason]]
    if (length(ids) == 0) next
    ids[is.na(ids)] <- "unknown"
    counts <- table(ids, useNA = "ifany")
    message(sprintf(
      "Skipped %d %s mutant(s) for %s (%s)",
      length(ids), labels[[reason]], file_name,
      paste(sprintf("%s: %d", names(counts), counts), collapse = ", ")
    ))
  }
}

#' Generate Mutants for a Single R File
#'
#' Creates mutants for a single R source file by combining AST-based mutations
#' from the C++ mutation engine with fallback line-deletion mutants.
#'
#' Mutants that cannot change behaviour are not written: those whose code is
#' identical to the original or to another mutant, and those that simple rules
#' show to be equivalent (for example `paste` to `paste0` with a single
#' argument). A message gives their number per file.
#'
#' @param src_file Path to an R source file.
#' @param out_dir Directory where mutant files are written. This argument is
#'   required so that the function never writes to the current working directory
#'   unless the caller explicitly requests it.
#' @param max_mutants Optional cap on the number of returned mutants. If set,
#'   a random subset of generated mutants is returned.
#' @param max_line_deletions Maximum number of line-deletion mutants generated
#'   per file (a random subset of deletable lines). These complement the
#'   AST-based statement deletions by also covering top-level / non-block lines.
#'   Use `0` to disable line-deletion mutants entirely. Defaults to `5`.
#' @param operators Mutation operators to apply: a character vector of
#'   operator ids and families, read left to right, where a `-` prefix removes
#'   (e.g. `c("default", "seq_idiom", "-bool_flip")`). `NULL` uses the option
#'   `mutator.operators`, or `"default"` if it is unset. See
#'   [mutation_operators()].
#' @param changes Optional data frame of changed lines, with columns `file`,
#'   `start`, and `end`, as returned by [git_changes()] or [diff_changes()].
#'   When given, only the mutants whose source span overlaps these lines are
#'   kept, and files without changes are not mutated. Relative paths are resolved against the working
#'   directory for `mutate_file()` and against `pkg_dir` for `mutate_package()`.
#'   `NULL` (the default) mutates everything.
#' @param changes_scope With `changes`, which mutants to keep: those on the
#'   changed lines (`"lines"`, the default), or all those in the top-level
#'   expressions, typically function definitions, that the changes touch
#'   (`"functions"`). The latter also counts lines removed inside a function.
#'
#' @return A list of mutants. Each element contains:
#' \describe{
#'   \item{`path`}{Path to the mutant file.}
#'   \item{`info`}{Formatted mutation metadata (file, source range, and details).}
#'   \item{`loc`}{Machine-readable location: a list with `file_path`,
#'   `start_line`, and `end_line` (the latter two `NA` when unavailable), and
#'   `operator_id`, the id of the mutation operator that produced the mutant
#'   (e.g. `"rel_swap"`, `"stmt_delete"`).}
#' }
#'
#' @examples
#' src <- tempfile(fileext = ".R")
#' writeLines("add <- function(x, y) x + y", src)
#' mutants <- mutate_file(src, out_dir = tempfile("mutations_"), max_mutants = 1)
#' length(mutants)
#'
#' @export
mutate_file <- function(src_file, out_dir, max_mutants = NULL,
                        max_line_deletions = 5, operators = NULL,
                        changes = NULL, changes_scope = c("lines", "functions")) {
  changes_scope <- match.arg(changes_scope)
  operators <- resolve_operators(operators)
  max_mutants <- normalize_max_mutants(max_mutants)
  max_line_deletions <- normalize_max_mutants(max_line_deletions, "max_line_deletions")
  if (is.null(max_line_deletions)) {
    stop("`max_line_deletions` must be a single non-negative whole number.", call. = FALSE)
  }

  rows <- NULL
  if (!is.null(changes)) {
    rows <- file_changes(normalize_changes(changes, getwd()), src_file, changes_scope)
    if (nrow(rows) == 0) {
      return(list())
    }
  }

  dir.create(out_dir, showWarnings = FALSE)
  old_options <- options(keep.source = TRUE)
  on.exit(options(old_options), add = TRUE)

  # Honour in-source `# mutator:ignore*` directives. A whole-file directive
  # short-circuits generation; region directives are applied below.
  excl <- ignore_directive_ranges(readLines(src_file, warn = FALSE))
  if (isTRUE(excl$whole_file)) {
    return(list())
  }
  line_delete_ranges <- ranges_for_operator(excl$ranges, "line_delete")
  exclude_lines <- if (length(line_delete_ranges) > 0) {
    unique(unlist(lapply(line_delete_ranges, function(r) seq.int(r[1], r[2]))))
  } else {
    integer()
  }

  parsed <- parse(src_file, keep.source = TRUE)
  if (is.null(attr(parsed, "srcref"))) {
    attr(parsed, "srcref") <- lapply(parsed, function(x) c(1L, 1L, 1L, 1L))
  }
  changed_lines <- if (!is.null(rows)) lines_in_scope(rows, parsed, changes_scope)

  raw_mutations <- tryCatch(
    .Call(C_mutate_file, parsed, operators),
    error = function(e) {
      message("C_mutate_file error: ", e$message)
      list()
    }
  )

  # When the optional 'imputesrcref' package is installed, build a read-only
  # imputed copy of the file's functions once, to sharpen operator-mutant
  # locations below. NULL (and a no-op) otherwise.
  imputed_exprs <- if (imputesrcref_available()) {
    tryCatch(build_imputed_exprs(parsed), error = function(e) NULL)
  } else {
    NULL
  }

  results <- list()
  base_name <- basename(src_file)
  idx <- 1L

  message(sprintf("Generated %d AST-based mutants for %s", length(raw_mutations), base_name))

  # A mutant changes a single top-level expression, so it is a no-op when its
  # deparsed code equals the original's, and two mutants are identical only
  # when they change the same expression into the same text.
  orig_code <- tryCatch(deparse_exprs(parsed), error = function(e) NULL)
  seen <- new.env(hash = TRUE, parent = emptyenv())
  skipped <- list(no_op = character(), duplicate = character(), trivial = character())
  outside_changes <- 0L
  file_functions <- defined_names(parsed)

  # AST-driven mutants
  for (m in raw_mutations) {
    if (!is.list(m) && !is.language(m)) next
    code <- tryCatch(deparse_exprs(m), error = function(e) NULL)
    if (length(code) == 0) next

    info <- attr(m, "mutation_info")

    # Skip mutants whose source span overlaps a `# mutator:ignore-*` region
    # before writing any file. (Operator mutants report their enclosing
    # top-level expression's bounds, so this excludes at function granularity.)
    op_id <- if (is.list(info) && !is.null(info$operator_id)) info$operator_id else NA_character_
    if (is.list(info) && is_excluded_range(info$start_line, info$end_line, excl$ranges, op_id)) {
      next
    }

    if (length(orig_code) == length(code)) {
      changed <- which(code != orig_code)
      if (length(changed) == 0) {
        skipped$no_op <- c(skipped$no_op, op_id)
        next
      }
      # Environment names are capped at 10000 bytes, so bucket by expression
      # index and text size, and compare the texts within a bucket.
      text <- paste(code[changed], collapse = "\r")
      bucket <- paste(paste(changed, collapse = ","), nchar(text, type = "bytes"))
      if (text %in% seen[[bucket]]) {
        skipped$duplicate <- c(skipped$duplicate, op_id)
        next
      }
      seen[[bucket]] <- c(seen[[bucket]], text)

      if (length(changed) == 1) {
        rule <- trivial_equivalence_rule(parsed[[changed]], m[[changed]], op_id, file_functions)
        if (!is.na(rule)) {
          skipped$trivial <- c(skipped$trivial, rule)
          next
        }
      }
    }

    # Sharpen the reported location: to the precise sub-expression span when the
    # optional imputesrcref oracle is available, otherwise at least to the
    # enclosing statement line via the original keep.source tree. 
    if (is.list(info)) {
      info <- refine_mutation_info(info, parsed, imputed_exprs, m)
    }
    # After refinement: before it, an operator mutant spans its whole function.
    if (!is.null(changed_lines) &&
      !(is.list(info) && overlaps_lines(info$start_line, info$end_line, changed_lines))) {
      outside_changes <- outside_changes + 1L
      next
    }

    out_file <- file.path(out_dir, sprintf("%s_%03d.R", base_name, idx))
    writeLines(paste(code, collapse = "\n"), out_file)

    if (is.null(info) || (is.character(info) && length(info) == 1 && info == "")) info <- "<no info>"

    results[[length(results) + 1]] <- list(path = out_file, info = info)
    idx <- idx + 1L
  }
  report_skipped_mutants(skipped, base_name)
  if (outside_changes > 0) {
    message(sprintf(
      "Skipped %d mutant(s) outside the changed lines for %s", outside_changes, base_name
    ))
  }

  # Fallback string-deletion mutants
  if ("line_delete" %in% operators) {
    results <- c(
      results,
      delete_line_mutants(src_file, out_dir, base_name,
        max_del       = max_line_deletions,
        start_idx     = length(results) + 1L,
        exclude_lines = exclude_lines,
        only_lines    = changed_lines
      )
    )
  }

  if (!is.null(max_mutants) && length(results) > max_mutants) {
    results <- results[base::sample.int(length(results), max_mutants)]
  }

  for (i in seq_along(results)) {
    raw_info <- results[[i]]$info
    results[[i]]$loc <- mutation_location(src_file = src_file, raw_info = raw_info)
    results[[i]]$info <- format_mutation_info(
      src_file = src_file,
      raw_info = raw_info
    )
  }

  results
}


#' Run Mutation Testing for an R Package
#'
#' Mutates all `.R` files under a package's `R/` directory, runs the package's
#' tests against each mutant in parallel, and summarizes mutation outcomes.
#'
#' @details
#' The example is not run during routine automated checks because it creates and
#' mutation-tests a throwaway package, which is too slow for that context.
#'
#' Test strategy is, by default, detected automatically:
#' \itemize{
#'   \item If `tests/testthat/` exists, the mutant is loaded in-process with
#'   `pkgload::load_all()` (no installation) and its tests are run the way the
#'   package's own `tests/testthat.R` harness runs them, i.e. with the same
#'   arguments (notably any `filter`) that the harness passes to
#'   `testthat::test_check()`, via `testthat::test_dir()`.
#'   \item Otherwise, if `inst/tinytest/` exists, the mutant is loaded in-process
#'   with `pkgload::load_all()` (no installation) and its tests are run with
#'   `tinytest::run_test_dir("inst/tinytest")`.
#'   \item Otherwise, if `tests/` exists, mutator installs the mutant package
#'   with `--install-tests` and runs `tools::testInstalledPackage()`.
#' }
#' Pass `strategy` to override this (for example to run a `testthat` or `tinytest`
#' package through the slower installed-tests path for comparison).
#'
#' @param pkg_dir Path to the package directory.
#' @param cores Number of parallel workers used for mutant test execution.
#' @param isFullLog Logical; if `TRUE`, prints per-mutant logs, timeout info,
#'   and the mutation score per operator.
#' @param detectEqMutants Logical; if `TRUE`, every generated mutant is analyzed
#'   for equivalence using the OpenAI-based workflow *before* the test suites are
#'   run. Mutants judged equivalent are recorded as survived without running
#'   their tests, as no test can kill an equivalent mutant;
#'   the remaining mutants are tested as usual.
#' @param mutation_dir Optional directory to store generated mutant files.
#'   If `NULL`, a temporary directory is used.
#' @param max_mutants Sample that number of mutants for testing. If `NULL`,
#'   all mutants are tested.
#' @param timeout_seconds Optional timeout in seconds for each mutant run.
#'   If `NULL`, timeout is derived from baseline runtime with a small minimum
#'   floor. With the `per_test` backend or tinytest, a mutant that runs only part of the
#'   suite gets a shorter timeout: a floor covering the fixed cost of a run
#'   (twice the time a run spends outside tests, at least 20 seconds) plus three
#'   times its expected test time, from the test durations measured during
#'   coverage. An explicit `timeout_seconds` applies to every mutant. Still works
#'   with compiled native code.
#' @param config_dir Directory searched for a `.openai_config` file when
#'   `detectEqMutants = TRUE` (see [get_openai_config()]). Defaults to the
#'   current working directory.
#' @param max_line_deletions Maximum number of line-deletion mutants per `.R`
#'   file (passed to [mutate_file()]); `0` disables them. Defaults to `0`, since
#'   line-deletion mutants are largely redundant with the AST block-deletion
#'   mutants generated by default.
#' @param cran Logical; if `TRUE` (the default), tests run in "CRAN mode": the
#'   `NOT_CRAN` environment variable is set to `"false"` in the test subprocess
#'   so `testthat::skip_on_cran()` / `skip_if_offline()` guards take effect and
#'   the same tests CRAN would run are used (skipping network/slow tests the
#'   package marks). Set to `FALSE` to run the full suite (`NOT_CRAN = "true"`),
#'   as `devtools::test()` does.
#' @param fail_fast Logical; if `TRUE` (the default), a mutant's test run stops
#'   at the first failing test rather than running the whole suite. A mutant is
#'   `KILLED` as soon as one test detects it, so the remainder of the suite is
#'   wasted work. Set to `FALSE` to run the full suite for
#'   every mutant. Applies to the `testthat` strategy; the `tinytest` strategy
#'   always runs the full set of selected test files, and the installed-tests
#'   fallback already stops at the first failing test file regardless of this
#'   flag.
#' @param isolate Logical; if `FALSE` (the default), each mutant's package copy
#'   symlinks the unchanged directories of the original package (only the mutated
#'   `R/` file is materialised), which is fast but makes those directories shared
#'   writable state across the parallel workers. If `TRUE`, the `src/` and
#'   `tests/` directories (or `src/` and `inst/` under the `tinytest` strategy)
#'   are deep-copied into every mutant copy instead.
#'   Use `isolate = TRUE` when a package
#'   has **non-hermetic tests** that write files into `tests/` (or `src/`) and
#'   parallel runs therefore produce spurious `KILLED`/`HANG` verdicts; it gives
#'   each worker its own copy at the cost of extra disk. Note that running with
#'   `cores = 1` avoids such contention without the copy cost.
#' @param strategy Test strategy to use. `"auto"` (the default) picks the
#'   `testthat` strategy when `tests/testthat/` exists, the `tinytest` strategy
#'   when `inst/tinytest/` exists, and the installed-tests strategy otherwise.
#'   `"testthat"` forces the in-process `testthat::test_dir()` path (requires
#'   `tests/testthat/`). `"tinytest"` forces the in-process
#'   `tinytest::run_test_dir()` path (requires `inst/tinytest/`). Both in-process
#'   strategies load the package with `pkgload::load_all()`, which does not
#'   dispatch S4 methods defined on `...`-dispatching base generics such as
#'   `seq()`; a package that relies on those will fail the baseline, and the error
#'   points to `"tinytest-installed"`. `"tinytest-installed"` runs the tinytest
#'   suite against an installed copy (`R CMD INSTALL` + `tinytest::test_package()`,
#'   requires `inst/tinytest/`): slower than dev-mode but matches an installed
#'   package (correct S4 dispatch) and still supports coverage guidance.
#'   `"installed"` forces the `R CMD INSTALL --install-tests` +
#'   `tools::testInstalledPackage()` path (requires `tests/`).
#' @param exclude_files Optional character vector of shell-style glob patterns
#'   (e.g. `"import-standalone-*"`) matched against the **base names** of the
#'   `.R` files in `R/`. Matching files are skipped entirely before any mutants
#'   are generated. `NULL` (the default) mutates every file. This complements 
#'   the in-source `# mutator:ignore-file` and
#'   `# mutator:ignore-start` / `# mutator:ignore-end` directives, which exclude
#'   a whole file or a line region from within the source itself, optionally
#'   only for the operators they list (e.g.
#'   `# mutator:ignore-start seq_idiom, constants`). Note that for
#'   operator mutations the engine only resolves positions to the enclosing
#'   top-level definition, so a region directive excludes that function's
#'   operator mutants as a group (line-deletion mutants are excluded
#'   line-precisely).
#' @param coverage_guided Logical; if `TRUE`, only the tests that actually
#'   exercise a mutant's mutated line(s) are run for that mutant, instead of the
#'   whole suite. Coverage is measured once on the unmutated package with
#'   \pkg{covr}. A mutant on a line no test covers cannot be killed, so it is
#'   reported `SURVIVED` without running any test. Selection is at the test-*file*
#'   level; under the assumption that the suite deterministically exercises the
#'   code, it should not change a mutant's verdict, only which tests run. Defaults
#'   to `TRUE`. Coverage guidance is available under the `testthat`, `tinytest`,
#'   and `tinytest-installed` strategies; when the resolved strategy is the generic
#'   installed-tests fallback, mutator emits a warning and runs the full suite for
#'   every mutant. Pass `FALSE` to disable it (and silence that warning).
#' @param coverage_backend How `coverage_guided` attributes coverage to tests
#'   under the `testthat` strategy (ignored when `coverage_guided = FALSE` and for
#'   the tinytest strategies, which attribute coverage per test file and also run
#'   the cheapest covering files first). `"per_test"`
#'   (the default) instruments the package once and runs the suite a single time
#'   through a reporter that snapshots coverage per top-level test block
#'   (`test_that()` or `describe()`), and each mutant runs only the blocks that
#'   cover it, keeping the rest of their test files. It also records how long
#'   each block takes, for test case prioritization: a mutant first runs its
#'   cheapest covering blocks (up to 20% of their total time), and the others only
#'   if those pass; the mutants expected to take longest start first. This
#'   assumes that a block does not depend on what earlier blocks did, and that a
#'   test file can run more than once; if not, use `"per_file"`, which attributes
#'   coverage per test file and runs whole files.
#'   Both depend on covr internals. `"record_tests"` uses covr's `record_tests` in
#'   a single run and relies only on covr's public output but, because covr
#'   credits a covered line to the deepest test-directory frame, code reached
#'   through a `helper-*.R`/`setup-*.R` wrapper is attributed to the helper rather
#'   than the originating `test-*.R` file, and such mutants conservatively run the
#'   whole suite.
#' @param target_margin Optional desired half-width of the confidence interval on
#'   the mutation score, as a proportion (e.g. `0.05` for +/-5 percentage points).
#'   When set, the number of mutants to sample is derived from it using worst-case
#'   (p = 0.5) sizing at `confidence`, finite-population corrected and capped at the
#'   number of mutants generated (if the requested precision needs more mutants than
#'   exist, all are tested). Mutually exclusive with `max_mutants`. The required
#'   sample size depends on the target precision, not on program size (Gopinath et
#'   al., ISSRE 2015).
#' @param confidence Confidence level for `target_margin` sizing and for the
#'   Wilson confidence interval reported on a sampled mutation score. Default 0.95.
#' @param session How the `testthat` and `tinytest` strategies start the R session
#'   that runs a mutant's tests. `"new"` starts a new R each time. `"fork"` and
#'   `"reuse"` are faster: each worker keeps an R session with the test framework
#'   and the package's dependencies loaded. `"fork"` runs each mutant in a fork of
#'   it, so a mutant still cannot affect the next one; it is not available on
#'   Windows. `"reuse"` runs the mutants one after the other in the session itself,
#'   which it cleans up in between and restarts regularly. It then checks that the
#'   unmutated package still passes the tests that killed mutants in that session,
#'   and otherwise runs these mutants again in a new R. mutator warns and uses
#'   `"new"` with the strategies that install the package, or if the unmutated
#'   package fails its tests in a fork (e.g. because a dependency uses threads or
#'   Java) or in a session that already ran them. `"auto"` (the default) chooses,
#'   without a warning, between `"fork"` and `"new"` on Linux and macOS, and between
#'   `"reuse"` and `"new"` on Windows: it only reuses sessions if this should save
#'   more time than its checks take, given the time to start R and to run the tests.
#' @param max_show Maximum number of surviving mutants to print to the console;
#'   the remainder are summarised as "... and N more" but always remain in the
#'   returned `package_mutants`. Use `Inf` to print every survivor. Default 50.
#' @inheritParams mutate_file
#'
#' @return An invisible list with four components, and two more, `changes`
#'   and `changes_scope`, when `changes` is given:
#' \describe{
#'   \item{`package_mutants`}{Named list with mutant path, mutation info, status,
#'   and optional equivalence flags.}
#'   \item{`test_results`}{Named list mapping mutant IDs to statuses:
#'   `"KILLED"`, `"SURVIVED"`, or `"HANG"`.}
#'   \item{`timing`}{Named list of phase durations in seconds: `baseline`,
#'   `generation`, `test_execution`, and `equivalence_detection`.}
#'   \item{`summary`}{Named list with `generated`, `tested`, `killed`, `hanged`,
#'   `survived`, `mutation_score` (`NA` when no mutant was tested),
#'   `mutation_score_ci` (a length-2 percentage
#'   vector, or `NULL` when no sampling occurred), `confidence`, and
#'   `by_operator`, a data frame with one row per mutation operator and columns
#'   `operator`, `tested`, `killed`, `hanged`, `survived` and `mutation_score`.}
#'   \item{`changes`}{The changed lines the mutants were restricted to, with
#'   absolute paths.}
#'   \item{`changes_scope`}{`"lines"` or `"functions"`.}
#' }
#'
#' @examples
#' \donttest{
#' pkg <- file.path(tempdir(), "examplepkg")
#' dir.create(file.path(pkg, "R"), recursive = TRUE, showWarnings = FALSE)
#' dir.create(file.path(pkg, "tests", "testthat"), recursive = TRUE, showWarnings = FALSE)
#' writeLines(c(
#'   "Package: examplepkg",
#'   "Title: Example Package",
#'   "Version: 0.0.1",
#'   "Description: Minimal package for a mutator example.",
#'   "License: GPL-3",
#'   "Encoding: UTF-8"
#' ), file.path(pkg, "DESCRIPTION"))
#' writeLines("export(add)", file.path(pkg, "NAMESPACE"))
#' writeLines("add <- function(x, y) x + y", file.path(pkg, "R", "add.R"))
#' writeLines(
#'   "testthat::expect_equal(add(1, 2), 3)",
#'   file.path(pkg, "tests", "testthat", "test-add.R")
#' )
#' result <- mutate_package(pkg, cores = 1, max_mutants = 1, timeout_seconds = 10)
#' names(result)
#' }
#'
#' @export
mutate_package <- function(pkg_dir, cores = max(1, parallel::detectCores() - 2),
                           isFullLog = FALSE, detectEqMutants = FALSE,
                           mutation_dir = NULL, max_mutants = NULL,
                           timeout_seconds = NULL, config_dir = getwd(),
                           max_line_deletions = 0, cran = TRUE,
                           fail_fast = TRUE, isolate = FALSE,
                           exclude_files = NULL,
                           strategy = c(
                             "auto", "testthat", "tinytest",
                             "tinytest-installed", "installed"
                           ),
                           coverage_guided = TRUE,
                           coverage_backend = c("per_test", "per_file", "record_tests"),
                           target_margin = NULL, confidence = 0.95,
                           max_show = 50L, operators = NULL,
                           changes = NULL, changes_scope = c("lines", "functions"),
                           session = c("auto", "new", "fork", "reuse")) {
  strategy <- match.arg(strategy)
  session <- match.arg(session)
  changes_scope <- match.arg(changes_scope)
  operators <- resolve_operators(operators)
  # Number of surviving mutants to print to the console (the rest remain in the
  # returned `package_mutants`). `Inf` prints them all.
  if (length(max_show) != 1 || is.na(max_show) ||
    (is.finite(max_show) && max_show < 0)) {
    stop("`max_show` must be a single non-negative number (or `Inf`).", call. = FALSE)
  }
  coverage_backend <- match.arg(coverage_backend)
  if (!is.logical(coverage_guided) || length(coverage_guided) != 1L ||
    is.na(coverage_guided)) {
    stop("`coverage_guided` must be a single TRUE or FALSE.", call. = FALSE)
  }
  if (!is.numeric(confidence) || length(confidence) != 1L || is.na(confidence) ||
    confidence <= 0 || confidence >= 1) {
    stop("`confidence` must be a single number strictly between 0 and 1 (e.g. 0.95).",
      call. = FALSE)
  }
  if (!is.null(target_margin)) {
    if (!is.numeric(target_margin) || length(target_margin) != 1L || is.na(target_margin) ||
      target_margin <= 0 || target_margin >= 1) {
      stop("`target_margin` must be a single number strictly between 0 and 1 -- the desired confidence-interval half-width on the mutation score, e.g. 0.05 for +/-5 percentage points.",
        call. = FALSE)
    }
    if (!is.null(max_mutants)) {
      stop("Provide either `max_mutants` or `target_margin`, not both: `target_margin` derives the number of mutants to sample.",
        call. = FALSE)
    }
  }
  timeout_multiplier <- 1.5
  timeout_floor_seconds <- 20
  max_mutants <- normalize_max_mutants(max_mutants)
  max_line_deletions <- normalize_max_mutants(max_line_deletions, "max_line_deletions")
  if (is.null(max_line_deletions)) {
    stop("`max_line_deletions` must be a single non-negative whole number.", call. = FALSE)
  }
  if (!is.null(exclude_files) && !is.character(exclude_files)) {
    stop("`exclude_files` must be NULL or a character vector of file patterns.",
      call. = FALSE
    )
  }
  if (!is.null(timeout_seconds)) {
    if (!is.numeric(timeout_seconds) || length(timeout_seconds) != 1 || !is.finite(timeout_seconds)) {
      stop("`timeout_seconds` must be a single finite numeric value.", call. = FALSE)
    }
    if (timeout_seconds <= 0) {
      stop("`timeout_seconds` must be greater than 0.", call. = FALSE)
    }
    timeout_seconds <- as.numeric(timeout_seconds)
  }

  pkg_dir <- normalizePath(pkg_dir, mustWork = TRUE)
  changes <- normalize_changes(changes, pkg_dir)
  if (!is.null(changes) && changes_scope == "lines") {
    changes <- changes[!changes$deleted, , drop = FALSE]
  }
  r_files <- list_package_mutation_sources(pkg_dir, exclude_files, changes)
  if (!is.null(changes) && length(r_files) == 0) {
    message("No changed lines in the package's R files: nothing to mutate.")
    result <- build_package_mutation_result(
      mutants = list(), execution_results = list(), equivalence_info = list(),
      total_generated = 0L, confidence = confidence,
      timing = list(baseline = 0, generation = 0, test_execution = 0,
        equivalence_detection = 0)
    )
    result$changes <- changes
    result$changes_scope <- changes_scope
    return(invisible(result))
  }
  if (is.null(mutation_dir)) {
    mutation_dir <- tempfile("mutations_")
    dir.create(mutation_dir)
    on.exit(unlink(mutation_dir, recursive = TRUE), add = TRUE)
  } else {
    dir.create(mutation_dir, recursive = TRUE, showWarnings = FALSE)
  }

  test_context <- prepare_package_test_context(
    pkg_dir = pkg_dir,
    strategy = strategy,
    cran = cran,
    fail_fast = fail_fast,
    full_log = isFullLog,
    coverage_guided = coverage_guided,
    session = session,
    isolate = isolate
  )
  on.exit(cleanup_package_test_context(test_context), add = TRUE)
  test_strategy <- test_context$strategy
  harness_test_args <- test_context$harness_args
  coverage_guided <- test_context$coverage_guided

  baseline <- tryCatch(
    run_package_baseline(
      pkg_dir = pkg_dir,
      context = test_context,
      coverage_guided = coverage_guided,
      coverage_backend = coverage_backend
    ),
    error = function(e) {
      stop(sprintf("Cannot run mutation testing: the unmutated package failed.\n  %s", e$message),
        call. = FALSE
      )
    }
  )
  baseline_elapsed_seconds <- baseline$elapsed
  cov_map <- baseline$coverage_map

  generation <- generate_package_mutants(
    pkg_dir = pkg_dir,
    mutation_dir = mutation_dir,
    max_mutants = max_mutants,
    target_margin = target_margin,
    confidence = confidence,
    max_line_deletions = max_line_deletions,
    r_files = r_files,
    isolate = isolate,
    test_strategy = test_strategy,
    operators = operators,
    changes = changes,
    changes_scope = changes_scope
  )
  mutants <- generation$mutants
  total_generated <- generation$total_generated
  r_files <- generation$source_files
  generation_seconds <- generation$elapsed

  workers_to_use <- max(1, min(cores, max(1, length(mutants))))

  mutant_test_plan <- build_mutant_test_plan(
    mutants = mutants,
    coverage_guided = coverage_guided,
    coverage_map = cov_map,
    pkg_dir = pkg_dir,
    harness_args = harness_test_args,
    filter_from_tokens = test_framework(test_strategy)$filter_from_tokens
  )

  equivalence <- analyze_package_mutant_equivalence(
    mutants = mutants,
    enabled = detectEqMutants,
    config_dir = config_dir,
    workers = workers_to_use
  )
  equivalence_info <- equivalence$info
  equivalence_seconds <- equivalence$elapsed
  mutant_test_plan <- apply_equivalence_to_test_plan(
    mutant_test_plan,
    equivalence_info
  )

  calibrate <- function() {
    determine_mutant_timeout(
      explicit_timeout = timeout_seconds,
      baseline_seconds = baseline_elapsed_seconds,
      workers = workers_to_use,
      mutants = mutants,
      pkg_dir = pkg_dir,
      source_files = r_files,
      isolate = isolate,
      test_context = test_context,
      full_log = isFullLog,
      multiplier = timeout_multiplier,
      floor_seconds = timeout_floor_seconds
    )
  }
  timeouts <- calibrate()
  # Calibration already ran the unmutated tests in the pool, if it ran. Its parallel
  # runs may also fail for other reasons, hence the check on a single run.
  pool <- test_context$session_pool
  if (pool_active(pool) && pool$auto && length(mutants) > 0L) {
    suite_seconds <- timeouts$scale$contended
    choose_session(
      pool, names(mutants), mutant_test_plan,
      if (is.null(suite_seconds)) baseline_elapsed_seconds else suite_seconds
    )
  }
  if (pool_active(pool) && length(mutants) > 0L && !timeouts$passed) {
    if (!session_pool_works(test_context, pkg_dir, timeouts$timeout)) {
      abandon_session_pool(pool, unmutated_failure(pool))
      timeouts <- calibrate()
    } else if (pool$swap && identical(pool$mode, "fork")) {
      # With "reuse", the second pass checks this.
      pool$swap <- session_pool_works(test_context, pkg_dir, timeouts$timeout, on_base = TRUE)
    }
  }
  if (pool_active(pool) && pool$auto && length(mutants) > 0L) {
    message(if (identical(pool$mode, "fork")) {
      "Running each mutant in a fork of a loaded R session."
    } else {
      "Running the mutants in reused R sessions, which should save time."
    })
  }

  execution <- execute_package_mutants(
    mutants = mutants,
    test_plan = mutant_test_plan,
    test_context = test_context,
    timeout_seconds = timeouts$timeout,
    workers = workers_to_use,
    timeout_scale = timeouts$scale,
    copy_package = function(src_file, mutated_file, root) {
      create_mutant_package_copy(
        pkg_dir, src_file, mutated_file, root,
        isolate = isolate, test_strategy = test_strategy
      )
    }
  )
  test_run_seconds <- execution$elapsed

  timing <- list(
    baseline = baseline_elapsed_seconds,
    generation = generation_seconds,
    test_execution = test_run_seconds,
    equivalence_detection = equivalence_seconds
  )

  result <- build_package_mutation_result(
    mutants = mutants,
    execution_results = execution$results,
    equivalence_info = equivalence_info,
    total_generated = total_generated,
    confidence = confidence,
    timing = timing,
    full_log = isFullLog
  )
  if (!is.null(changes)) {
    result$changes <- changes
    result$changes_scope <- changes_scope
  }
  report_package_mutation_result(
    result,
    pkg_dir = pkg_dir,
    detect_equivalence = detectEqMutants,
    max_show = max_show,
    full_log = isFullLog
  )
  invisible(result)
}
