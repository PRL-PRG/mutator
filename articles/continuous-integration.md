# Continuous integration

This vignette explains how to run mutator on a package in GitHub Actions
using the reusable workflow that ships with the package, how to gate a
pull request on a minimum mutation score, and how to publish a badge.

## The reusable workflow

mutator provides a reusable workflow at
`PRL-PRG/mutator/.github/workflows/mutation-testing.yaml`. A repository
adopts it with a short caller workflow rather than by copying any
script. The workflow checks out your package, installs it together with
mutator and its dependencies, runs
[`mutate_package()`](https://prl-prg.github.io/mutator/reference/mutate_package.md),
uploads a results artifact, and writes a Markdown summary to the run’s
Summary tab.

Add `.github/workflows/mutation-testing.yaml` to your repository:

``` yaml
on:
  pull_request:
  push:
    branches: [main, master]
  workflow_dispatch:

name: mutation-testing

jobs:
  mutation:
    uses: PRL-PRG/mutator/.github/workflows/mutation-testing.yaml@v0.4.0
    with:
      target-margin: "0.10"
```

Pin to a released tag such as `@v0.4.0`. The reusable workflow lives in
the mutator package repository and is versioned with the package, so the
tag you pin matches a mutator release. Bump the tag in your caller when
you want to move to a newer release. You can also pin to a branch (for
example `@main`) to track the latest changes, at the cost of
reproducibility.

## Inputs

All inputs are optional.

| Input | Default | Meaning |
|----|----|----|
| `target-margin` | `"0.10"` | Sample mutants to this plus or minus CI half-width, as a proportion. Empty tests every mutant. |
| `max-mutants` | `""` | Fixed cap on sampled mutants. Takes precedence over `target-margin`. |
| `fail-under` | `""` | Fail the job when the score is below this percentage. |
| `show-confidence-interval` | `true` | Show the confidence interval with a sampled mutation score in the badge and job summary. |
| `cores` | `"0"` | Parallel workers. `"0"` auto-detects. |
| `timeout-seconds` | `""` | Per-mutant timeout. Empty derives it from the baseline run. |
| `isolate` | `true` | Deep-copy `src/` and `tests/` per mutant, for non-hermetic suites. |
| `coverage-guided` | `true` | Run only the tests covering each mutated line. Disabled automatically, with a warning, for installed-tests packages. |
| `coverage-backend` | `per_test` | How coverage is attributed to tests: `"per_test"` (per top-level test block), `"per_file"` (per test file) or `"record_tests"` (covr’s own attribution, which falls back to the whole suite for code reached through helper files). |
| `exclude-files` | `""` | Glob patterns of `R/` files to skip. |
| `operators` | `""` | Mutation operators, e.g. `"default, seq_idiom, -bool_flip"`. Empty uses the default set. See [`mutation_operators()`](https://prl-prg.github.io/mutator/reference/mutation_operators.md). |
| `changes` | `""` | Mutate only changed code: `pr` for a pull request’s changes, or a git ref. Empty mutates the whole package. See below. |
| `changes-scope` | `lines` | `functions` mutates whole functions with changes instead of the changed lines only. |
| `badge-label` | `mutator` | Label shown on the shields.io badge. |
| `deploy-badge` | `false` | Publish a badge. Requires `contents: write`. |
| `badge-branch` | `gh-pages` | Branch the badge JSON is deployed to. |
| `mutator-source` | `cran` | Where mutator is installed from: `cran`, `r-universe`, `github`, or `local`. See below. |
| `mutator-ref` | the matching release tag | Git ref used by the `github` source and by the fallback. |
| `mutator-fallback` | `true` | Install from GitHub when CRAN or r-universe cannot provide mutator. |
| `r-universe-repo` | `https://prl-prg.r-universe.dev` | Repository consulted when `mutator-source` is `r-universe`. |
| `mutator-spec` | `""` | Explicit pak spec, overriding `mutator-source` entirely. |
| `install-imputesrcref` | `true` | Install the optional imputesrcref package to refine mutant locations. |
| `r-version` | `release` | R version passed to `setup-r`. |

## Where mutator is installed from

By default the workflow installs the released mutator from CRAN. If that
install fails – most importantly while a release is still working its
way through CRAN, but also when a source build fails on the runner – it
retries against the GitHub tag matching the workflow you pinned, logs a
warning on the run, and carries on. Nothing has to change in your caller
for the fallback to happen.

Set `mutator-source` to pick a different source:

| Value | Installs |
|----|----|
| `cran` (default) | The released version from CRAN, with the GitHub fallback. |
| `r-universe` | The build from <https://prl-prg.r-universe.dev>, which tracks the development version, with the GitHub fallback. |
| `github` | `PRL-PRG/mutator` at `mutator-ref`. No fallback, since this is already the fallback source. |
| `local` | Nothing: the package under test *is* mutator, so the checkout provides it. |

``` yaml
jobs:
  mutation:
    uses: PRL-PRG/mutator/.github/workflows/mutation-testing.yaml@v0.4.0
    with:
      mutator-source: r-universe
```

`mutator-ref` fixes which commit the `github` source and the fallback
use. It defaults to the tag the workflow is versioned with, so a caller
pinned to `@v0.4.0` also falls back to mutator `v0.4.0` rather than to a
moving `main`. Point it at `main` to track development, at the cost of
reproducibility:

``` yaml
    with:
      mutator-source: github
      mutator-ref: main
```

Set `mutator-fallback: false` to fail the job instead of falling back,
which is the right choice when you specifically want to test against the
released package. For anything the four sources do not cover,
`mutator-spec` takes a raw [pak](https://pak.r-lib.org) spec and
overrides `mutator-source`; no fallback is attempted for it.

## Enforcing a minimum mutation score

Set `fail-under` to the percentage below which the job should fail. The
workflow computes the mutation score, and if it is below the threshold
the job exits non-zero, which blocks the pull request:

``` yaml
jobs:
  mutation:
    uses: PRL-PRG/mutator/.github/workflows/mutation-testing.yaml@v0.4.0
    with:
      fail-under: "75"
      target-margin: "0.05"
```

Two points make a threshold gate reliable:

1.  Reduce sampling noise. The score is estimated from a sample of
    mutants, so a run-to-run variation exists. Use a tighter
    `target-margin` (for example `"0.05"`) or a large `max-mutants` when
    you gate on `fail-under`, so the estimate does not cross the
    threshold by chance. The half-width you choose is roughly how far
    the reported score can sit from the true score.
2.  Ratchet the threshold. Start `fail-under` at, or slightly below,
    your current score, then raise it as you add tests. This locks in
    progress without failing the build on the day you adopt it.

Leave `fail-under` empty to report the score on every run without
failing.

The measured score, its confidence interval, and the killed, survived,
and hanged counts appear in the run’s Summary tab and in the uploaded
artifact regardless of whether a threshold is set.

## Mutating only the changes of a pull request

On a large package, a full run on every pull request is slow, and most
mutants are in code the pull request did not touch. Set `changes: pr` to
mutate only the lines the pull request changes:

``` yaml
jobs:
  mutation:
    uses: PRL-PRG/mutator/.github/workflows/mutation-testing.yaml@v0.4.0
    with:
      changes: pr
```

The changes are taken with
`git_changes(since = "origin/<base branch>")`, so the workflow checks
out the full history. On other events, such as a push to `main`,
`changes: pr` mutates the whole package, so the badge still shows the
score of the whole package. A git ref instead of `pr`, such as
`origin/main`, mutates the changes since that ref on every event.

Runs of the whole package write `mutation-summary.json` next to the
badge JSON, and `deploy-badge` deploys both to `badge-branch`. A run
with `changes` reads that file and also shows the score of the whole
package, from its last full run, in the Summary tab. Runs with `changes`
never write the badge, so it always shows the score of the whole
package.

When the pull request changes no R code, the run stops before the test
suite: no mutant is tested, the score is reported as none, and
`fail-under` does not fail the job.

Set `changes-scope: functions` to mutate the whole functions that the
pull request changes, including functions where lines were only removed.
It tests more mutants.

A score on a few changed lines rests on a few mutants, so its confidence
interval is wide. Prefer a lower `fail-under` for such runs, or leave it
empty and read the surviving mutants in the uploaded results.

## Badge

Set `deploy-badge: true` and grant the caller job `contents: write`. The
workflow writes a [shields.io endpoint](https://shields.io/endpoint)
JSON file and deploys it to `gh-pages` (or `badge-branch`):

``` yaml
jobs:
  mutation:
    permissions:
      contents: write
    uses: PRL-PRG/mutator/.github/workflows/mutation-testing.yaml@v0.4.0
    with:
      deploy-badge: true
```

Reference the badge in your README, replacing `OWNER/REPO`:

``` markdown
![mutator](https://img.shields.io/endpoint?url=https://raw.githubusercontent.com/OWNER/REPO/gh-pages/mutation-score.json)
```

This reads the JSON straight from `badge-branch` via
`raw.githubusercontent.com`, so no GitHub Pages setup is needed. If you
instead fetch it through a pkgdown Pages site
(`https://OWNER.github.io/REPO/mutation-score.json`), GitHub Pages must
be activated and serving from `badge-branch`, or the badge will not
appear.

The badge is labelled `mutator`; its message shows the score and, when
the run sampled mutants, a compact asymmetric confidence interval such
as `83.2% -5.2/+4.7% (95% CI)`. The badge colour tracks the score: green
above 80%, yellow above 60%, orange above 40%, and red below.

Set `show-confidence-interval: false` to show only the mutation score in
both the badge and the job summary. The confidence interval remains part
of the uploaded mutation results.

## Permissions and private dependencies

The workflow reads `GITHUB_TOKEN` to install packages from GitHub, which
is provided automatically. You only need to set
`permissions: contents: write` on the caller job when `deploy-badge` is
true, because publishing the badge pushes to a branch. Pull request runs
never deploy the badge.

If your package depends on packages that are not on CRAN, pass them
through `extra-packages` as pak specs:

``` yaml
    with:
      extra-packages: "github::owner/dependency, any::somePackage"
```

## Tuning the run

Mutation testing runs the test suite once per mutant, so a large package
can take a while. To keep CI fast:

- Cap work with `max-mutants`, or let `target-margin` size the sample
  for you.
- `coverage-guided` is on by default and runs only the tests that cover
  each mutated line. It applies to packages tested with testthat; for
  installed-tests packages the workflow warns and runs the full suite.
- Use `exclude-files` to skip generated or vendored files under `R/`.
- Raise `cores` on a larger runner, or leave it at `"0"` to use every
  core.

See the [Configuration
article](https://prl-prg.github.io/mutator/articles/configuration.md)
for how these options behave in detail.
