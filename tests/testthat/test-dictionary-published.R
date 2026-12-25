# tests/testthat/test-dictionary-published.R: dictionary.csv against the cran-subjects.db that
# run_update() writes.
.dictionary_csv <- normalizePath(test_path("..", "..", "dictionary.csv"), mustWork = FALSE)

.dictionary_run <- function(r, ...) {
  run_update(fake_io(r$db, r$out), withr::local_tempdir(.local_envir = parent.frame()), "daily", r$vf, st, ...)
}

test_that("the run publishes a description of every table and column", {
  # The scheduled run sets this: a missing description must not cost the day.
  skip_if(nzchar(Sys.getenv("SKIP_DICTIONARY_TEST")), "SKIP_DICTIONARY_TEST is set")
  r <- cold()
  rows <- read_dictionary(.dictionary_csv)
  for (db in c(r$out, .dictionary_run(r))) {
    con <- DBI::dbConnect(RSQLite::SQLite(), db)
    expect_equal(dictionary_problems(con, rows), character(0))
    expect_equal(DBI::dbReadTable(con, "data_dictionary"), rows)
    DBI::dbDisconnect(con)
    m <- jsonlite::read_json(file.path(dirname(db), "manifest.json"))
    expect_equal(m$tables$data_dictionary, nrow(rows))
  }
})

# With a dictionary of its own, so that a fault in dictionary.csv cannot fail it.
test_that("data_dictionary is in the published file, whose size and hash the manifest gives", {
  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(c('"table_name","column_name","description","unit","null_means","source"',
               '"subjects","","One row per subject.","","",""'), csv)
  db <- .dictionary_run(cold(), dictionary_csv = csv)
  expect_equal(q(db, "SELECT description FROM data_dictionary")$description, "One row per subject.")
  m <- jsonlite::read_json(file.path(dirname(db), "manifest.json"))
  expect_equal(m$tables$data_dictionary, 1L)
  expect_true(m$complete)
  expect_equal(m$db_bytes, file.size(db))
  expect_equal(m$db_sha256, file_sha256(db))
  # The next run reads its state from this file and is not disturbed by the table.
  expect_named(read_state(db), STATE_TABLES)
})

test_that("a dictionary that cannot be read is a warning, and the rest is published", {
  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines('"table_name","description"', csv)
  r <- cold()
  expect_output(db <- .dictionary_run(r, dictionary_csv = csv),
                "^::warning::data_dictionary not written: .*no column")
  m <- jsonlite::read_json(file.path(dirname(db), "manifest.json"))
  expect_null(m$tables$data_dictionary)
  expect_equal(m$tables$subjects, 2L)
  expect_true(m$complete)
})
