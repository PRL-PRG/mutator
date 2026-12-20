# A throwaway git repository with a commit of `files` (named list of lines).
make_git_repo <- function(files) {
  repo <- tempfile("repo_")
  dir.create(repo)
  git(repo, "init", "-q", "-b", "main")
  write_files(repo, files)
  git(repo, "add", "-A")
  git(repo, "commit", "-q", "-m", "init")
  normalizePath(repo)
}

git <- function(repo, ...) {
  res <- processx::run("git", c(
    "-c", "user.name=t", "-c", "user.email=t@example.com", "-c", "commit.gpgsign=false",
    ...
  ), wd = repo, error_on_status = FALSE)
  if (res$status != 0L) stop(res$stderr)
  invisible(res$stdout)
}

write_files <- function(repo, files) {
  for (name in names(files)) {
    dir.create(dirname(file.path(repo, name)), recursive = TRUE, showWarnings = FALSE)
    writeLines(files[[name]], file.path(repo, name))
  }
}
