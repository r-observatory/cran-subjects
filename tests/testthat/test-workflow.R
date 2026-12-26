workflow_text <- function(file = "update.yml") {
  path <- test_path("..", "..", ".github", "workflows", file)
  paste(readLines(path, warn = FALSE), collapse = "\n")
}

# The lines of one block, from its opening line up to the next line at the same indent.
yaml_block <- function(txt, opens, indent) {
  lines <- strsplit(txt, "\n", fixed = TRUE)[[1]]
  starts <- grep(sprintf("^%s\\S", strrep(" ", indent)), lines)
  hit <- starts[vapply(starts, opens, NA, lines = lines)]
  if (length(hit) != 1L) return("")
  end <- c(starts[starts > hit] - 1L, length(lines))[1]
  paste(lines[hit:end], collapse = "\n")
}
workflow_step <- function(txt, name) {
  yaml_block(txt, function(i, lines) {
    nxt <- grep("^      - ", lines)
    to <- c(nxt[nxt > i] - 1L, length(lines))[1]
    any(trimws(sub("^      - ", "", lines[i:to])) == paste("name:", name))
  }, 6L)
}
workflow_job <- function(txt, job) yaml_block(txt, function(i, lines) lines[i] == paste0("  ", job, ":"), 2L)

test_that("the workflow has both schedules and the pinned values", {
  txt <- workflow_text()
  for (needle in c("0 3 * * 1", "30 5 * * *", "MODEL_SHA256", "LLAMA_SHA256",
                   "qwen3-8b-q4km-d98cdcbd", "keepalive:", "cran-subjects-update",
                   "cancel-in-progress: false", "timeout-minutes: 330")) {
    expect_true(grepl(needle, txt, fixed = TRUE), info = needle)
  }
})

test_that("the pinned hashes match the config", {
  txt <- workflow_text()
  expect_true(grepl(MODEL_SHA256, txt, fixed = TRUE))
  expect_true(grepl(LLAMA_SHA256, txt, fixed = TRUE))
  expect_true(grepl(LLAMA_ASSET, txt, fixed = TRUE))
  expect_true(grepl(MODEL_URL, txt, fixed = TRUE))
})

test_that("downloads are not softened and the script fetches the previous database", {
  txt <- workflow_text()
  expect_false(grepl("|| true", txt, fixed = TRUE))
  expect_false(grepl("|| echo", txt, fixed = TRUE))
  expect_false(grepl("gh release download[^\n]*cran-subjects\\.db", txt))
})

test_that("naming setup never fails the run, while its hash checks stay strict", {
  txt <- workflow_text()
  for (step in c("Install llama.cpp", "Restore the model", "Download and check the model")) {
    expect_match(workflow_step(txt, step), "continue-on-error: true", fixed = TRUE, info = step)
  }
  llama <- workflow_step(txt, "Install llama.cpp")
  model <- workflow_step(txt, "Download and check the model")
  expect_match(llama, 'echo "$LLAMA_SHA256  $LLAMA_ASSET" | sha256sum -c -', fixed = TRUE)
  expect_match(llama, 'rm -f "$LLAMA_ASSET"', fixed = TRUE)
  expect_match(model, 'echo "$MODEL_SHA256  $MODEL_PATH" | sha256sum -c -', fixed = TRUE)
  expect_match(model, 'rm -f "$MODEL_PATH"', fixed = TRUE)
  expect_match(workflow_step(txt, "Restore the model"), "path: ${{ env.MODEL_PATH }}", fixed = TRUE)
  build <- workflow_step(txt, "Build the subjects database")
  expect_match(build, "Rscript scripts/update.R", fixed = TRUE)
  expect_no_match(build, "continue-on-error", fixed = TRUE)
})

test_that("every job that runs R sets a UTF-8 locale", {
  for (wf in list(c("update.yml", "update"), c("remind.yml", "remind"), c("test.yml", "test"))) {
    job <- workflow_job(workflow_text(wf[1]), wf[2])
    expect_match(job, "\n    env:\n      LANG: C.UTF-8\n", fixed = TRUE, info = wf[1])
  }
})

test_that("the workflow holds no key and no secret other than the token", {
  txt <- workflow_text()
  expect_false(grepl("ANTHROPIC", txt, fixed = TRUE))
  used <- regmatches(txt, gregexpr("secrets\\.[A-Za-z_]+", txt))[[1]]
  expect_true(all(used == "secrets.GITHUB_TOKEN"))
})

test_that("every publish rewrites the release notes from the run", {
  build <- workflow_step(workflow_text(), "Build the subjects database")
  expect_match(build, "Rscript scripts/notes.R out/", fixed = TRUE)
  publish <- workflow_step(workflow_text(), "Publish to the \"current\" release")
  expect_match(publish, "--notes-file out/release-notes.md --latest", fixed = TRUE)
  expect_match(publish, "gh release edit current --notes-file out/release-notes.md", fixed = TRUE)
})

test_that("every publish also keeps the month's snapshot release", {
  snap <- workflow_step(workflow_text(), "Keep the month's snapshot release")
  expect_match(snap, "snapshot-$(date -u +%Y-%m)", fixed = TRUE)
  expect_match(snap, "cp classifications/subjects.json out/classifications.json", fixed = TRUE)
  expect_match(snap, "--latest=false", fixed = TRUE)
  expect_match(snap, 'Rscript scripts/publish.R out "$month" cran-subjects.db manifest.json classifications.json',
               fixed = TRUE)
})

# `gh release upload --clobber` deletes every old asset before it uploads, so one failed call on
# 2026-11-25 left the current release without the database the next daily run starts from.
test_that("no release asset is deleted before its replacement is on the release", {
  txt <- workflow_text()
  expect_false(grepl("--clobber", txt, fixed = TRUE))
  expect_false(grepl("gh release upload", txt, fixed = TRUE))
  for (step in c("Publish to the \"current\" release", "Keep the month's snapshot release")) {
    block <- workflow_step(txt, step)
    expect_match(block, "Rscript scripts/publish.R out", fixed = TRUE, info = step)
    expect_match(block, "GH_REPO: ${{ github.repository }}", fixed = TRUE, info = step)
  }
  current <- workflow_step(txt, "Publish to the \"current\" release")
  expect_match(current, "\n          Rscript scripts/publish.R out current cran-subjects.db manifest.json\n",
               fixed = TRUE)
})

# The two publish steps as GitHub runs them, against the fake release of helper-publish.R.
RELEASED <- list("cran-subjects.db" = "old database", "manifest.json" = "old manifest")
subjects_checkout <- function(env = parent.frame()) {
  root <- local_checkout(list("cran-subjects.db" = "new database", "manifest.json" = "new manifest",
                              "release-notes.md" = "notes"), env = env)
  dir.create(file.path(root, "classifications"))
  writeLines("{}", file.path(root, "classifications", "subjects.json"))
  root
}

test_that("the database goes up before the manifest, and then the notes", {
  gh <- local_fake_gh(RELEASED)
  r <- run_step("Publish to the \"current\" release", subjects_checkout())
  expect_identical(r$status, 0L)
  expect_identical(uploads(gh$calls()), c("cran-subjects.db", "manifest.json"))
  expect_setequal(gh$names(), names(RELEASED))
  expect_equal(gh$text("cran-subjects.db"), "new database")
  expect_equal(utils::tail(gh$calls(), 1L), "release edit current --notes-file out/release-notes.md")
})

test_that("an upload that fails leaves the old database on the release and fails the job", {
  gh <- local_fake_gh(RELEASED, fail = "upload")
  r <- run_step("Publish to the \"current\" release", subjects_checkout())
  expect_gt(r$status, 0L)
  expect_setequal(gh$names(), names(RELEASED))
  expect_equal(gh$text("cran-subjects.db"), "old database")
  expect_length(grep("^release edit", gh$calls()), 0L)
})

# A snapshot is written every day of its month, and never again after. What the run of the last day
# left undone there is for the runs of the week after to finish.
test_that("the snapshot step finishes what an earlier run left undone, in the month before as well", {
  root <- subjects_checkout()
  dir.create(file.path(root, "bin"))
  writeLines(c("#!/bin/sh",
               "case \"$*\" in *'7 days ago'*) day=2026-11-27 ;; *) day=2026-12-04 ;; esac",
               "echo \"${day%-*}\""), file.path(root, "bin", "date"))
  Sys.chmod(file.path(root, "bin", "date"), "755")
  withr::local_path(file.path(root, "bin"), action = "prefix")
  gh <- local_fake_gh(c(RELEASED["manifest.json"], leftover("cran-subjects.db", "whole database")))
  r <- run_step("Keep the month's snapshot release", root)
  expect_identical(r$status, 0L)
  calls <- gh$calls()
  # First this month's, then its publish, and last the month before: should that one need a person,
  # this month still has its snapshot.
  expect_identical(grep("/releases/tags/", calls, value = TRUE),
                   sprintf("api -i repos/%s/releases/tags/snapshot-2026-%s --jq .id", PUB_REPO, c("12", "12", "11")))
  expect_lt(grep("-X PATCH .* -f name=cran-subjects.db$", calls)[1], grep("^release upload ", calls)[1])
  expect_identical(uploads(calls), c("cran-subjects.db", "manifest.json", "classifications.json"))
  expect_true(all(grepl("^release upload snapshot-2026-12 ", grep("^release upload", calls, value = TRUE))))
  expect_setequal(gh$names(), c(names(RELEASED), "classifications.json"))
  expect_equal(gh$text("cran-subjects.db"), "new database")
})

test_that("a missing description fails a pull request and not the scheduled run", {
  expect_match(workflow_step(workflow_text(), "Run unit tests"),
               '\n          SKIP_DICTIONARY_TEST: "true"\n', fixed = TRUE)
  test_yml <- workflow_text("test.yml")
  expect_match(test_yml, "\n  pull_request:", fixed = TRUE)
  expect_match(workflow_step(test_yml, "Run unit tests"), "run: Rscript tests/testthat.R", fixed = TRUE)
  expect_no_match(test_yml, "SKIP_DICTIONARY_TEST:", fixed = TRUE)
})
