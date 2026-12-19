# Changed Lines from a Unified Diff

Reads a unified diff, such as the output of `git diff`, `diff -u`, or a
pull request's patch, and returns the lines it adds or modifies, for the
`changes` argument of
[`mutate_package()`](https://prl-prg.github.io/mutator/reference/mutate_package.md)
and
[`mutate_file()`](https://prl-prg.github.io/mutator/reference/mutate_file.md).

## Usage

``` r
diff_changes(diff, root = ".")
```

## Arguments

- diff:

  Path to a diff file, or the diff itself as a character vector (one or
  more lines).

- root:

  Directory the paths in the diff are relative to, typically the
  repository root where the diff was made. Defaults to the working
  directory.

## Value

A data frame with one row per range of changed lines, and columns `file`
(absolute path), `start`, `end`, and `deleted`. Rows with
`deleted = TRUE` mark where lines were removed, between `start` and the
next line; only `changes_scope = "functions"` uses them.

## Details

Only added and modified lines count: removed lines no longer exist in
the new files, and context lines did not change. Deleted and binary
files are ignored. Line numbers refer to the new side of the diff, so
they must match the files that will be mutated.

## Examples

``` r
patch <- c(
  "--- a/R/add.R",
  "+++ b/R/add.R",
  "@ -1,2 +1,3 @",
  " add <- function(x, y) {",
  "+  stopifnot(is.numeric(x))",
  "   x + y"
)
diff_changes(patch, root = "mypkg")
#> [1] file    start   end     deleted
#> <0 rows> (or 0-length row.names)
```
