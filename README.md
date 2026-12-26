# cran-subjects

This pipeline finds subjects among CRAN packages for the R Observatory site. A subject is a group of packages that belong together, found from package text, repository topics and dependencies. The pipeline also finds community collections, such as the tidyverse, where a community has already declared its own set of packages. Subjects and collections are kept apart, task views are not changed, and Bioconductor packages keep their biocViews.

It reads the latest `observatory.db` from the `r-observatory/data` release. Each week it clusters current CRAN packages with TF-IDF, a truncated SVD, nearest neighbours and dependency links, starting from last week's clusters. Published subjects hold steady between classifications: each keeps its id, slug, name and packages, new packages join it by their links, and new subjects form only from packages that no published subject holds. New subjects are named with a free open model, Qwen3 8B, run by llama.cpp with both pinned by SHA-256. Each month an LLM classifies subjects as keep, split, merge or hold, and those classifications in `classifications/subjects.json` are applied by subject id on the next weekly run. Only a classification retires, splits or merges a published subject, always with a redirect. Each day it places new packages into existing subjects and finds collections again. The data is written to a SQLite database and published to the `r-observatory/cran-subjects` GitHub repository for downstream consumers.

## Data Access

```bash
gh release download current \
  --repo r-observatory/cran-subjects \
  --pattern "cran-subjects.db"
```

```r
download.file(
  "https://github.com/r-observatory/cran-subjects/releases/download/current/cran-subjects.db",
  "cran-subjects.db", mode = "wb"
)
library(RSQLite)
con <- dbConnect(SQLite(), "cran-subjects.db")

# The ten largest published subjects
dbGetQuery(con, "
  SELECT slug, name, size
  FROM subjects
  WHERE status IN ('named', 'judged')
  ORDER BY size DESC
  LIMIT 10
")

# The members of a collection
dbGetQuery(con, "
  SELECT m.package, m.tier, m.attached
  FROM collection_members m
  JOIN collections c USING (collection_id)
  WHERE c.slug = 'tidyverse'
")
```

```python
import sqlite3
import urllib.request

urllib.request.urlretrieve(
    "https://github.com/r-observatory/cran-subjects/releases/download/current/cran-subjects.db",
    "cran-subjects.db",
)
con = sqlite3.connect("cran-subjects.db")

# Collections and how many members each has
for row in con.execute("""
    SELECT c.slug, c.kind, COUNT(*) AS members
    FROM collections c
    JOIN collection_members m USING (collection_id)
    WHERE c.status = 'active'
    GROUP BY c.collection_id
    ORDER BY members DESC
"""):
    print(row)
```

The database is about 9 MB and not compressed. For CRAN's data together with the other R Observatory sources, use [r-observatory/data](https://github.com/r-observatory/data) or the site, [observe.rstats.dev](https://observe.rstats.dev).

## What to know before you use it

- Use only subjects whose `status` is `named` or `judged`. The `held` ones are set aside; `held_reason` says why. The `retired` ones are kept for their `redirect_to`, the `subject_id` that took over.
- `subject_members` keeps former members. For the members now, use `"left" IS NULL`.
- `size` counts the current members for which the subject is the main one (`is_primary = 1`). A count of all current members is higher, since a package can be in more than one subject.
- Not every package is in a subject: 24,975 of the 26,197 on CRAN were in a published one on 2026-12-24.
- The names, descriptions and grouping come from a program and from language models, not from the packages' authors. The classifications in use are from 21 and 22 October 2026.
- `first_seen` begins on 2026-10-21, when this pipeline started, and says nothing about the age of a subject or package.

## Updates

A run starts every day at 05:30 UTC, places new packages and replaces the files on `current` a few minutes later. The weekly run, which clusters again, is due on Mondays at 03:00 UTC but GitHub often starts it hours late. To see how fresh the data is, read `generated_at` in [manifest.json](https://github.com/r-observatory/cran-subjects/releases/download/current/manifest.json).

## Output

`cran-subjects.db` and `manifest.json` are published on the rolling `current` release. The manifest carries `generated_at`, `db_filename`, `db_bytes`, `db_sha256`, `tables` and `complete`. Each month's last state is also kept on a `snapshot-YYYY-MM` release, with a copy of that month's classifications as `classifications.json`, so any month can be restored.

- `subjects` - one row per subject (key `subject_id`): `subject_id`, `slug`, `name`, `description`, `status`, `held_reason`, `named_by`, `named_at`, `classification_at`, `first_seen`, `last_seen`, `redirect_to`, `size`. The status is `held`, `named`, `judged` or `retired`, and only `named` and `judged` rows are published. A slug never changes once published, and a retired subject keeps its row with `redirect_to` pointing at the subject that took most of its members.
- `subject_members` - one row per package in a subject (key `subject_id`, `package`): `subject_id`, `package`, `is_core`, `is_primary`, `reason_kind`, `reason_value`, `joined`, `left`. A package can sit in more than one subject, and `is_primary` marks its main one. `reason_kind` and `reason_value` hold the plain fact behind the placement. Former members are kept with a `left` date.
- `subject_name_basis` - the packages a subject held when it was named or last classified: `subject_id`, `package`.
- `subject_task_views` - the task views that overlap a subject: `subject_id`, `view`, `in_common`.
- `collections` - one row per collection (key `collection_id`): `collection_id`, `slug`, `kind`, `package`, `github_owner`, `title`, `description`, `maintainer`, `first_seen`, `last_seen`, `status`. The kind is `package` or `organization`, and the status is `active` or `gone`.
- `collection_members` - the packages that count as members (key `collection_id`, `package`): `collection_id`, `package`, `tier`, `attached`. The tier is `installed` for packages the collection package installs and `organization` for the other CRAN packages of its GitHub organization.
- `collection_mentions` - packages that name a collection without being members: `collection_id`, `package`, `source`.
- `seen_packages` - the first day each package now on CRAN was seen: `package`, `first_seen`. A package that leaves CRAN loses its row.
- `pipeline_runs` - one row per run: `run_at`, `mode`, `n_packages`, `n_subjects_published`, `n_held`, `n_named_calls`, `n_collections`.
- `weekly_clusters` - the cluster each package fell in on the last weekly run, before any classification: `package`, `cluster`. The next weekly run starts its clustering from them.
- `subject_cluster_basis` - the cluster each subject sat in when it was last classified or formed: `subject_id`, `package`. A judged subject whose cluster this week overlaps it less than 0.7 has drifted and waits for the next classification.
- `data_dictionary` - what each table and column means.

## Running

```sh
Rscript scripts/update.R out/ --mode weekly   # weekly run, daily with --mode daily
Rscript scripts/judge.R prepare out/judge/    # monthly, from /judge-subjects
Rscript tests/testthat.R                      # unit tests
```

Each month a reminder issue lists the subjects waiting for a classification: new names, held names, subjects that drifted from the clustering, and published subjects under ten packages. Run `/judge-subjects` in this repository, then commit `classifications/subjects.json`.

## Feedback

Found a bug, a wrong number, or a missing package? Report it at [r-observatory/feedback](https://github.com/r-observatory/feedback/issues/new/choose). All feedback about R Observatory, the site, the data, and the pipelines, is tracked in one place.

## License

This repository is proprietary. Copyright (c) 2026 HJJB, LLC. All rights reserved; see [LICENSE](LICENSE).
