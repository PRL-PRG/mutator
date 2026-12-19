test_that("mutate_package marks timed-out mutants as HANG", {
    mutate_package <- resolve_mutator_fn("mutate_package")

    pkg_info <- create_test_package("testMutatorTimeoutHang")
    on.exit(cleanup_test_package(pkg_info), add = TRUE)

    mutation_dir <- tempfile("mutations_hang_")
    dir.create(mutation_dir, recursive = TRUE)
    on.exit(unlink(mutation_dir, recursive = TRUE), add = TRUE)

    mut_path <- file.path(mutation_dir, "my_abs.R_001.R")
    writeLines("my_abs <- function(x) x", mut_path)

    testthat::local_mocked_bindings(
        mutate_file = function(...) {
            list(list(path = mut_path, info = "mock mutation"))
        },
        .package = "mutator"
    )
    testthat::local_mocked_bindings(
        run_mutant_jobs = function(ids, start_one, workers) lapply(ids, function(...) "HANG"),
        .package = "mutator"
    )

    result <- mutate_package(
        pkg_dir = pkg_info$pkg_dir,
        cores = 1,
        mutation_dir = mutation_dir
    )

    expect_equal(unname(unlist(result$test_results)), "HANG")
    expect_equal(result$package_mutants[[1]]$status, "HANG")
})

test_that("mutate_package passes explicit timeout to inline worker execution", {
    mutate_package <- resolve_mutator_fn("mutate_package")

    pkg_info <- create_test_package("testMutatorExplicitTimeout")
    on.exit(cleanup_test_package(pkg_info), add = TRUE)

    mutation_dir <- tempfile("mutations_timeout_override_")
    dir.create(mutation_dir, recursive = TRUE)
    on.exit(unlink(mutation_dir, recursive = TRUE), add = TRUE)

    mut_path <- file.path(mutation_dir, "my_abs.R_001.R")
    writeLines("my_abs <- function(x) x", mut_path)

    observed_timeout <- NA_real_

    testthat::local_mocked_bindings(
        mutate_file = function(...) {
            list(list(path = mut_path, info = "mock mutation"))
        },
        .package = "mutator"
    )
    testthat::local_mocked_bindings(
        run_mutant_jobs = function(ids, start_one, workers) lapply(ids, start_one),
        start_mutant_job = function(id, pkg_dir_list, test_plan,
                                    test_context, timeout_seconds) {
            observed_timeout <<- timeout_seconds
            "SURVIVED"
        },
        .package = "mutator"
    )

    result <- mutate_package(
        pkg_dir = pkg_info$pkg_dir,
        cores = 1,
        mutation_dir = mutation_dir,
        timeout_seconds = 12.5
    )

    expect_true(is.list(result))
    expect_equal(observed_timeout, 12.5)
})

# The derived-timeout floor is unit-tested directly against determine_mutant_timeout()
# in test-package-orchestration-internals.R, rather than by mocking run_mutant_jobs here.

