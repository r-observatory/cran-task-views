# cran-task-views

This pipeline records CRAN task-view membership over time: which packages
belong to which task view, when they were added or removed, and whether they
are listed as core. CRAN task views themselves only reflect current
membership, so this fills that gap by replaying each view's edit history.

It enumerates the task-view repositories under the `cran-task-views` GitHub
org (the `ctv` toolkit repo itself is excluded, since it is not a task view)
and, for each view, walks the git history of its markdown source, parsing the
inline `r pkg(...)` code spans at every revision to get a package-to-core
snapshot. Snapshots are diffed pairwise into an append-only event log, which
is then replayed into a current membership table. The pipeline is
dependency-light: it uses `git` and `gh` plus base-R string parsing, with no
`ctv`/knitr/pandoc toolchain. The aggregated data is written to a SQLite
database and published to the `r-observatory/cran-task-views` GitHub
repository for downstream consumers.

The record goes back to 2005. Before the task views moved to GitHub in 2021
and 2022, each view was a `.ctv` XML file in the ctv project's SVN repository on
R-Forge, with its packages in a `<packagelist>` block. R-Forge is being
retired, so that history is kept as a git bundle on the `rforge-svn-archive`
release of this repository. `scripts/svn_era.R` extracted it once into
`data/svn-era-events.tsv` and `data/svn-era-views.tsv`, which every run reads.
CRAN published from the XML until the move was done, while some GitHub copies
were still half converted. So each view's XML history runs to its last XML
edit, and its GitHub history takes over after that day, starting from the list
the XML ended with. Each day is read once, at its last commit, so an edit and
its revert on the same day leave no trace. Old names are folded
into the current ones (for example, `gR` into `GraphicalModels`). Views that
never moved to GitHub (Genetics, Graphics, Multivariate, SocialSciences) are
kept as retired views, and their final XML files are in `data/retired-views/`.

## Get the data

`cran-task-views.db` (about 2.5 MB, not compressed) is on the rolling `current` release.

```sh
gh release download current --repo r-observatory/cran-task-views --pattern cran-task-views.db
```

```r
download.file(
  "https://github.com/r-observatory/cran-task-views/releases/download/current/cran-task-views.db",
  "cran-task-views.db", mode = "wb"
)
library(DBI)
con <- dbConnect(RSQLite::SQLite(), "cran-task-views.db")

# The packages in a view now, core packages first
dbGetQuery(con, "
  SELECT package, core, added_date
  FROM cran_task_view_membership
  WHERE view = 'Bayesian' AND currently_member = 1
  ORDER BY core DESC, package
")

# When a package joined and left views
dbGetQuery(con, "
  SELECT view, event_type, event_date
  FROM cran_task_view_events
  WHERE package = 'lme4'
  ORDER BY event_date
")
dbDisconnect(con)
```

```python
import sqlite3
import urllib.request

urllib.request.urlretrieve(
    "https://github.com/r-observatory/cran-task-views/releases/download/current/cran-task-views.db",
    "cran-task-views.db",
)
con = sqlite3.connect("cran-task-views.db")
print(con.execute(
    "SELECT view, COUNT(*) FROM cran_task_view_membership"
    " WHERE currently_member = 1 GROUP BY view ORDER BY 2 DESC"
).fetchall())
con.close()
```

For CRAN's data together with the other R Observatory sources, use
[r-observatory/data](https://github.com/r-observatory/data) or the site,
[observe.rstats.dev](https://observe.rstats.dev).

## Tables

- `cran_task_views` - one row per task view: `name`, `topic`, `maintainer`,
  `url`, `updated`, `retired` (the date a retired view left CRAN, NULL for a
  current view). Key `name`.
- `cran_task_view_events` - the append-only membership event log: `view`,
  `package`, `event_type` (`added`, `removed`, `core_change`), `event_date`,
  `core`, `source` (`svn` for the R-Forge years, `git` for GitHub, and
  `retired` for the packages of a retired view, removed on its retirement day).
  Key `view`, `package`, `event_type`, `event_date`.
- `cran_task_view_membership` - one row for every package that has ever been in a
  view, derived from the event log: `view`, `package`, `added_date`,
  `removed_date`, `currently_member`, `core`. Key `view`, `package`.

## What to know before you use it

- For the members now, use `currently_member = 1`: `cran_task_view_membership` keeps
  former members too.
- A package can be added, removed and added again. The membership table has one row for
  it, with the dates of its latest stay; the whole story is in the events.
- `cran_task_views` has the four retired views as well. Leave them out with
  `retired IS NULL`.
- A view can list a package that has left CRAN. 86 of the 6,365 current memberships
  did on 2026-12-24.
- The first `svn` events are of 2005-02-28, when the history begins: packages listed
  that day may have been in the view before.

## Updates

A run starts every day at 06:00 UTC, rebuilds everything from the views' histories and
replaces the files on `current` a few minutes later. There are no dated copies. To see
how fresh the data is, read `generated_at` in
[manifest.json](https://github.com/r-observatory/cran-task-views/releases/download/current/manifest.json),
which also lists the rows per table and the size and sha256 of the database.

Task-view membership is factual data drawn from each view's own history;
every view remains attributed to its maintainer of record, as published by
CRAN.

## Running

```sh
Rscript scripts/update.R out/            # full rebuild, replays all revisions
Rscript scripts/update.R out/ --bootstrap  # full rebuild
Rscript tests/testthat.R                 # unit tests
Rscript scripts/svn_era.R extract ctv-rforge-svn-history.bundle   # rebuild data/ from the archive
```

## License

Each task view belongs to its maintainers. This repository is proprietary. Copyright (c) 2026 HJJB, LLC. All rights reserved; see [LICENSE](LICENSE).

## Feedback

Found a bug, a wrong number, or a missing package? Report it at [r-observatory/feedback](https://github.com/r-observatory/feedback/issues/new/choose). All feedback about R Observatory, the site, the data, and the pipelines, is tracked in one place.
