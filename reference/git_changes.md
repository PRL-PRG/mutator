# Changed Lines from git

Runs `git diff` and returns the lines it adds or modifies, for the
`changes` argument of
[`mutate_package()`](https://prl-prg.github.io/mutator/reference/mutate_package.md)
and
[`mutate_file()`](https://prl-prg.github.io/mutator/reference/mutate_file.md).
By default, compares the last commit with the working tree, staged and
unstaged changes alike, and counts untracked `.R` files as changed in
full.

## Usage

``` r
git_changes(
  from = "HEAD",
  to = NULL,
  since = NULL,
  staged = FALSE,
  ignore_whitespace = FALSE,
  dir = "."
)
```

## Arguments

- from:

  Commit, branch, or tag to compare from.

- to:

  Commit, branch, or tag to compare to, or `NULL` (the default) for the
  working tree.

- since:

  Branch to compare with instead of `from`: the changes in the working
  tree since the current branch forked from it (their merge base), as in
  a pull request. Cannot be combined with `from` or `to`.

- staged:

  If `TRUE`, only the staged changes (compared with `from`).

- ignore_whitespace:

  If `TRUE`, ignore changes in whitespace only.

- dir:

  A directory inside the git repository.

## Value

A data frame as returned by
[`diff_changes()`](https://prl-prg.github.io/mutator/reference/diff_changes.md).

## Details

The line numbers must match the files that will be mutated, so when `to`
is a commit, the changed `.R` files in the working tree must be as in
`to`; otherwise `git_changes()` raises an error. The same holds with
`staged = TRUE`: the changed `.R` files must have no unstaged changes.

## Examples

``` r
if (FALSE) { # \dontrun{
# Uncommitted changes
mutate_package("mypkg", changes = git_changes(dir = "mypkg"))
# Changes of the current branch
mutate_package("mypkg", changes = git_changes(since = "main", dir = "mypkg"))
} # }
```
