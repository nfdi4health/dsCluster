# Project: dsCluster (until 2.0.0: dsClusterAnalysis)

## What this repo is

A DataSHIELD server-side package: functions for cluster analysis. Its counterpart is
`nfdi4health/dsClusterClient`. Moved to `nfdi4health` on 2026-12-14.

**Renamed (2026-12-15):** the package is `dsCluster` since release 2.0.0, a
breaking release (until then `dsClusterAnalysis`). The GitHub repository
was renamed the same day (formerly `nfdi4health/dsClusterAnalysis`); GitHub redirects the former addresses. The function names stay as they are (`ds.kmeans`, `kmeansDS`, ...).

## How to work here

- **Branches:** work goes into `dev` through pull requests from feature
  branches; `main` only gets releases, through a `dev` -> `main` pull
  request (`release-trigger.yml` checks, merges and starts
  `release-publish.yml`). Commits follow Conventional Commits
  (`commitlint.yml`): they decide the version.
- **Claude Code sessions** name every branch `agent-suggest/<type>/<topic>`
  (type as in the commit messages: `fix`, `feat`, `ci`, `docs`, ...) and
  open one pull request per branch into `dev`, never stacked on another
  branch. `cleanup-suggestion-branch.yml` deletes these branches once
  their pull request is closed.
- **Breaking changes:** before any commit that marks a breaking change
  (`type!:` or a `BREAKING CHANGE:` footer), and before any change that
  would break callers or users without such a marker, ask the maintainer
  first: what breaks (inputs, arguments, file formats, behaviour), for
  whom, and whether a non-breaking way exists.
- **Workflows** in `.github/workflows/` are short callers of
  `nfdi4health/datashield-workflows@v1`; read the workflow there instead
  of guessing what an input does. Issue triage runs on the API (the
  repository's Anthropic service account); the implementer runs in a
  private runner repository; the roxygen and test bots are not set up
  yet (decided 2026-12-14: later).
- **Releases** are real since 2.0.0 (`release-publish.yml`: `dry-run: false`):
  a `dev` -> `main` pull request tags and publishes the next version, and
  `dev` is then moved forward to `main` (job `update-dev`; a pull request
  into `dev` instead when `dev` got commits meanwhile: merge that one with
  a merge commit). The
  CRAN step after it stays a dry run (see 3.). **The 1.x versions are not
  maintained** (maintainer, 2026-12-15): no fixes or releases for them.
- **No authors in the function help** (maintainer, 2026-12-15): functions
  carry no `@author` line. People are credited in `DESCRIPTION`
  (`Authors@R`), and who changed what is in the commit history; the
  lines only went out of date. Don't add them back, in new functions
  either.

## To do

Cross items out when done instead of deleting them.

### 1. ~~R CMD check green on `dev`~~ (done 2026-12-14)

- ~~`DESCRIPTION`: `Authors@R`~~ (the maintainer as `aut`, `cre`).
- ~~`DESCRIPTION`: the `Remotes` pins removed~~, and `remotes`, `Matrix`
  and `clusterSim` from `Imports` (nothing used them).
- ~~**Objects by name**~~: every `eval(parse(text = x))` is replaced by
  `internal_loadServersideObject()` (`R/internal_loadServersideObject.R`),
  which does what dsBase 7.0's internal `.loadServersideObject()` does:
  `get()` in the calling environment, a clear error when the object is
  missing or NULL, `"D$var"` split on `$` and the column taken with `[[`,
  plus a check of the permitted classes. **Use it for every object a
  function receives by name; never `eval(parse())`.** Helpers that aren't
  exported are named `internal_...()`, one function per file.
- Fixed on the way: `nbclustDS` passed the name of `diss` on as text
  instead of the object; the `varSelLcm` functions failed for a data set
  with exactly one factor; `varSelLcmDS2` no longer writes the other
  studies' simulated data into its environment with `assign()`.

### Open questions (maintainer's decision, found 2026-12-14)

- ~~**`nbclustDS` returned the whole `NbClust` result**~~, including
  `Best.partition`: the cluster number of every individual, from an
  aggregate function. Fixed 2026-12-14 (maintainer's decision): it
  returns everything except `Best.partition` (`All.index`,
  `All.CriticalValues`, `Best.nc`). The assignment to clusters stays on
  the server (`kmeansDS`, `cutreeDS`).
- **`clusterPlotDS` returns a dendrogram of all individuals** (labels
  always hidden, but one leaf per individual and all merge heights).
  Whether that is acceptable is a disclosure decision.
- **`varSelLcm` functions:** factor levels must be numbers (the level
  names go through `as.numeric()`), and a data set needs at least one
  numeric variable and one factor. Either lift the limits or check for
  them with a clear message.
- **Tests:** the functions are tested directly; there is no test through
  DSLite with the client package yet (that is in the client package).

### 2. ~~Release 2.0.0~~ (released 2026-12-15)

- **Tag first:** the existing tags carry a `v` (`v1.0.0`), the shared
  release setup uses tags without it. Without a tag `1.0.1` on `main`,
  semantic-release would start counting from scratch.
- ~~The breaking pull request~~ (2026-12-15; the rename was the maintainer's decision): the
  package renamed to `dsCluster` (`DESCRIPTION`, `.Rproj`, README, tests;
  the function names kept) and `dry-run: false` in `release-publish.yml`.
  Its commit carries the `BREAKING CHANGE:` footer, which lists what
  changed for users since 1.0.1.
- The server package is released before the client package.
- ~~Afterwards the repository is renamed to `dsCluster`~~ (maintainer, 2026-12-15), and
  the README (badges, install lines) follows. The entry in the DataSHIELD package catalogue is the
  maintainer's.

### 3. CRAN (a candidate, maintainer 2026-12-14; no date)

In place since 2026-12-14, so they have run many times before a first
submission:

- `release-trigger.yml`: the job `cran-waiting-time` (`cran-wait-check.yml`).
  It passes while the package isn't on CRAN; afterwards a release needs 60
  days since the last submission, or the label `cran-hotfix` on the pull
  request. On `main` it is a required check (repo-governance's
  `protect-main-cran`): keep the job's name.
- `release-publish.yml`: the job `cran` (`cran-submit.yml`) after each
  release, as a dry run: it builds the package and shows what would be
  sent, sends nothing and sets no tag.

Before a real submission:

- ~~**Checked on ubuntu only**~~ (changed 2026-12-15, user: as dsAnalysis
  and dsSupportClient). `r-cmd-check.yml` and the check in
  `release-trigger.yml` now check the way CRAN does: `as-cran: true` on
  ubuntu, macOS and windows, with the released R and R-devel (R-devel
  only weekly, by hand and in the release check; macOS with R-devel left
  out: no binaries there). The older R (`oldrel-1`) is no longer checked.
  macOS only by hand and in the release check (user, 2026-12-15: about
  a quarter of the macOS jobs got no runner from GitHub, which fails the
  run); pull requests into `dev` and the weekly run check ubuntu and
  windows.
- **`cran-comments.md`** has placeholders for the check results and test
  environments: fill them in from the release check, and check Windows
  with win-builder (`devtools::check_win_devel()`).
- Then `dry-run: false` for the `cran` job in `release-publish.yml`, and
  the maintainer confirms CRAN's email after each submission.
