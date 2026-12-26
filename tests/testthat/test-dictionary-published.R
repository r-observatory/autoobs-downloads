# dictionary.csv against the files run_update() writes.
.dictionary_csv <- file.path(.ao_root, "dictionary.csv")

# A first run over two packages, with MirrorCache's answers taken from
# fill_truth(), and the paths of the files it leaves for the release.
.first_run <- function(out, dictionary) {
  ids <- c("R-a" = 1L, "R-b" = 2L)
  dbs <- withr::local_tempdir()
  .write_names_db(file.path(dbs, "cran.db"), "cran_names_all", c("a", "b"))
  .write_names_db(file.path(dbs, "bioc.db"), "bioc_names_all", character(0))
  io <- list(
    release_exists  = function() FALSE,
    list_packages   = function() names(ids),
    resolve_ids     = function(names) data.frame(package = names, id = unname(ids[names])),
    fetch_stats     = function(wanted)
      mc_counters(fill_truth(), ids[ids %in% wanted], "2026-06-11")[names(stats_row(1, 0, 0, 0, 0))],
    fetch_locations = function(names) data.frame(package = names, autocran_only = 1L),
    identity_dbs    = function() list(cran = file.path(dbs, "cran.db"), bioc = file.path(dbs, "bioc.db")),
    now             = function() as.POSIXct("2026-06-11 04:00:00", tz = "UTC"))
  res <- run_update(io, out, cran_floor = 1L, bioc_floor = 0L, dictionary = dictionary)
  file.path(out, c(res$changed_shards, res$manifest$counters$asset))
}

# The tables are spread over several files, so each file is compared with the
# rows about its own tables.
.undescribed <- function(files, rows) {
  found <- character()
  problems <- character()
  for (file in files) {
    con <- DBI::dbConnect(RSQLite::SQLite(), file)
    tables <- DBI::dbListTables(con)
    problems <- c(problems, dictionary_problems(con, rows[rows$table_name %in% tables, ]))
    DBI::dbDisconnect(con)
    found <- c(found, tables)
  }
  c(unique(problems), sprintf("%s is described but in no file", setdiff(rows$table_name, found)))
}

.dictionary_of <- function(file) {
  con <- DBI::dbConnect(RSQLite::SQLite(), file)
  on.exit(DBI::dbDisconnect(con))
  if (DBI::dbExistsTable(con, "data_dictionary")) DBI::dbReadTable(con, "data_dictionary")
}

test_that("the run publishes a description of every table and column", {
  # The daily job sets this: a missing description must not cost the day.
  skip_if(nzchar(Sys.getenv("SKIP_DICTIONARY_TEST")), "SKIP_DICTIONARY_TEST is set")
  out <- withr::local_tempdir()
  files <- .first_run(out, .dictionary_csv)
  expect_setequal(basename(files), c("autoobs-downloads-2026.db", "autoobs-downloads-recent.db",
                                     "autoobs-downloads-summary.db", "autoobs-counters-recent.db"))
  rows <- read_dictionary(.dictionary_csv)
  expect_equal(.undescribed(files, rows), character(0))
  for (file in files) expect_equal(.dictionary_of(file), rows, info = basename(file))
  manifest <- jsonlite::read_json(file.path(out, "manifest.json"))
  expect_equal(manifest$tables$data_dictionary, nrow(rows))
  expect_equal(manifest$db_sha256, file_sha256(file.path(out, "autoobs-downloads-summary.db")))
})

test_that("a dictionary that cannot be read is a warning, and the day is published without it", {
  bad <- withr::local_tempfile(fileext = ".csv", lines = '"table_name","description"')
  out <- withr::local_tempdir()
  expect_output(files <- .first_run(out, bad), "::warning::data_dictionary not written: .*no column")
  expect_length(files, 4L)
  for (file in files) expect_null(.dictionary_of(file), info = basename(file))
  manifest <- jsonlite::read_json(file.path(out, "manifest.json"))
  expect_named(manifest$tables, c("autoobs_downloads_summary", "autoobs_runs"))
})
