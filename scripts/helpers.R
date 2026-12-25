# scripts/helpers.R: pure functions used by update.R, unit-tested in tests/testthat/.

`%||%` <- function(a, b) if (is.null(a)) b else a

# Classify autoCRAN RPM names against the shared identity maps. Each binary is
# named "R-<cran-name>" (CRAN casing preserved), so strip a leading "R-" and
# resolve the remainder via robservatory::resolve_identity. The R- prefix asserts
# "is an R package," not CRAN-vs-Bioc, so prefix_hint is NULL (a "cran" hint would
# warn spuriously on legitimately-Bioc R-* builds). A name without a leading "R-",
# or one the resolver does not know, is origin='other' (honest unknown), so the
# promote-only filter in build_summary drops it.
resolve_identities <- function(names, maps) {
  n <- length(names)
  origin    <- rep("other", n)
  canonical <- rep(NA_character_, n)
  state     <- rep(NA_character_, n)
  for (i in seq_len(n)) {
    p <- names[i]
    if (!startsWith(p, "R-")) next  # not an R-<name> binary: leave as other
    stripped <- substring(p, nchar("R-") + 1L)
    r <- robservatory::resolve_identity(stripped, maps, prefix_hint = NULL)
    if (isTRUE(r$in_scope)) {
      origin[i]    <- r$origin
      canonical[i] <- r$canonical_name
      state[i]     <- r$identity_state
    }
  }
  data.frame(package = names, origin = origin,
             canonical_name = canonical, identity_state = state,
             stringsAsFactors = FALSE)
}

# Extract the primary.xml location href from an rpm-md repomd.xml document.
parse_repomd_primary_href <- function(xml_text) {
  doc <- xml2::read_xml(xml_text)
  xml2::xml_ns_strip(doc)
  node <- xml2::xml_find_first(doc, "//data[@type='primary']/location")
  if (length(node) == 0 || is.na(xml2::xml_attr(node, "href"))) return(NA_character_)
  xml2::xml_attr(node, "href")
}

# Extract the unique package names from an rpm-md primary.xml document. The
# autoCRAN binaries are named "R-<cran-name>" (e.g. R-Rcpp, R-aae.pop). A
# primary.xml is ~150 MB uncompressed with one <package> per arch, so this avoids
# building a DOM: <name> is the only such element per package, and the file is
# line-oriented. `xml` may be a single string or a vector of lines (the producer
# passes readLines() output to skip materializing the whole file as one string).
parse_primary_names <- function(xml) {
  lines <- if (length(xml) == 1L) strsplit(xml, "\n", fixed = TRUE)[[1]] else xml
  hits  <- grep("<name>", lines, fixed = TRUE, value = TRUE)
  # Extract EVERY <name>...</name> on each line (not just the last), so a line with
  # several elements, or a compact single-line primary.xml, is parsed correctly.
  m  <- regmatches(hits, gregexpr("<name>[^<]*</name>", hits, perl = TRUE))
  nm <- unlist(m, use.names = FALSE)
  nm <- sub("^<name>", "", sub("</name>$", "", nm))
  sort(unique(nm[nzchar(nm)]), method = "radix")  # locale-independent, deterministic
}

# Parse a MirrorCache /rest/package/<name> response into a numeric package id, or
# NA when the package is unknown / the response is malformed.
parse_id_response <- function(txt) {
  obj <- tryCatch(jsonlite::fromJSON(txt), error = function(e) NULL)
  if (is.null(obj) || is.null(obj$id) || length(obj$id) == 0) return(NA_integer_)
  as.integer(obj$id)
}

# Parse a MirrorCache /rest/package/<id>/stat_download response into the rolling
# download windows. MirrorCache returns the counts as JSON strings; they are
# coerced to integers here. A missing or empty body yields all-NA.
parse_stat_response <- function(txt) {
  empty <- list(cnt_today = NA_integer_, cnt_1d = NA_integer_, cnt_7d = NA_integer_,
                cnt_30d = NA_integer_, cnt_total = NA_integer_, first_seen = NA_integer_)
  obj <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = TRUE), error = function(e) NULL)
  if (is.null(obj) || is.null(obj$data)) return(empty)
  d <- obj$data
  if (is.data.frame(d)) { if (nrow(d) == 0) return(empty); d <- as.list(d[1, , drop = FALSE]) }
  else if (is.list(d)) { if (length(d) == 0) return(empty); d <- d[[1]] }
  else return(empty)
  gi <- function(k) { v <- d[[k]]; if (is.null(v) || length(v) == 0 || is.na(v[1])) NA_integer_ else as.integer(v[1]) }
  list(cnt_today = gi("cnt_today"), cnt_1d = gi("cnt_1d"), cnt_7d = gi("cnt_7d"),
       cnt_30d = gi("cnt_30d"), cnt_total = gi("cnt_total"), first_seen = gi("first_seen"))
}

# Extract the repository paths from a MirrorCache /rest/search/package_locations
# response (each entry carries a "path" like
# "/repositories/devel:/languages:/R:/autoCRAN/openSUSE_Tumbleweed/x86_64").
parse_location_paths <- function(txt) {
  obj <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = TRUE), error = function(e) NULL)
  if (is.null(obj) || is.null(obj$data)) return(character(0))
  d <- obj$data
  if (is.data.frame(d)) return(as.character(d$path %||% character(0)))
  if (is.list(d)) return(unlist(lapply(d, function(x) x$path), use.names = FALSE))
  character(0)
}

# Decide whether a package is served ONLY by autoCRAN: 1 if every location path is
# under an autoCRAN repo, 0 if any path is elsewhere (the distribution or another
# devel:languages:R: project, so its name-aggregated count is a superset), NA when
# no locations are known (cannot classify; left to retry on a later run).
classify_autocran_only <- function(paths) {
  if (length(paths) == 0) return(NA_integer_)
  as.integer(all(grepl("autoCRAN", paths, fixed = TRUE)))
}

# Build the per-day daily rows from a stats frame: the day's count is cnt_1d (the
# trailing-day download figure), attributed to `attribute_date` (the UTC day that
# just completed). Zero/NA days are dropped to keep the long-tail series compact.
build_daily_rows <- function(stats_df, attribute_date) {
  empty <- data.frame(package = character(0), date = character(0),
                      count = integer(0), stringsAsFactors = FALSE)
  if (nrow(stats_df) == 0) return(empty)
  keep <- !is.na(stats_df$cnt_1d) & stats_df$cnt_1d > 0
  if (!any(keep)) return(empty)
  data.frame(package = stats_df$package[keep], date = attribute_date,
             count = as.integer(stats_df$cnt_1d[keep]), stringsAsFactors = FALSE)
}

unix_to_date <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x)) return(NA_character_)
  format(as.POSIXct(as.numeric(x), origin = "1970-01-01", tz = "UTC"), "%Y-%m-%d")
}

# Write the daily-series table for one shard. daily_df has (package, date, count);
# days_df, when given, is written as autoobs_days beside it.
export_shard <- function(path, daily_df, days_df = NULL) {
  if (file.exists(path)) unlink(path)
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "PRAGMA journal_mode=DELETE")
  DBI::dbExecute(con, "
    CREATE TABLE autoobs_downloads_daily (
      package TEXT    NOT NULL,
      date    TEXT    NOT NULL,
      count   INTEGER NOT NULL,
      PRIMARY KEY (package, date))")
  DBI::dbExecute(con, "CREATE INDEX idx_add_date ON autoobs_downloads_daily(date)")
  if (nrow(daily_df) > 0) {
    DBI::dbWriteTable(con, "autoobs_downloads_daily",
      daily_df[c("package", "date", "count")], append = TRUE)
  }
  if (!is.null(days_df)) write_days(con, days_df)
  DBI::dbExecute(con, "VACUUM")
  invisible(NULL)
}

# Write a minimal SQLite file containing only the summary table (for the merger).
export_summary_shard <- function(path, summary) {
  if (file.exists(path)) unlink(path)
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "PRAGMA journal_mode=DELETE")
  DBI::dbExecute(con, summary_table_ddl("autoobs_downloads_summary"))
  if (nrow(summary) > 0) DBI::dbWriteTable(con, "autoobs_downloads_summary", summary, append = TRUE)
  DBI::dbExecute(con, "VACUUM")
  invisible(NULL)
}

# Shared DDL so the summary schema is identical in the summary-only shard and when
# embedded into the recent shard.
summary_table_ddl <- function(table) {
  sprintf("CREATE TABLE %s (
      package        TEXT,
      package_lower  TEXT,
      origin         TEXT,
      canonical_name TEXT,
      identity_state TEXT,
      id             INTEGER,
      total_1d       INTEGER,
      total_7d       INTEGER,
      total_30d      INTEGER,
      cnt_total      INTEGER,
      avg_daily_30d  REAL,
      rank_30d       INTEGER,
      trend          REAL,
      autocran_only  INTEGER,
      first_seen     TEXT,
      last_snapshot  TEXT,
      PRIMARY KEY (package))", table)
}

SUMMARY_COLS <- c("package", "package_lower", "origin", "canonical_name", "identity_state",
                  "id", "total_1d", "total_7d", "total_30d",
                  "cnt_total", "avg_daily_30d", "rank_30d", "trend",
                  "autocran_only", "first_seen", "last_snapshot")

empty_summary <- function() {
  as.data.frame(setNames(lapply(SUMMARY_COLS, function(x) switch(x,
    package = , package_lower = , origin = , canonical_name = , identity_state = ,
    first_seen = , last_snapshot = character(0),
    avg_daily_30d = , trend = numeric(0), integer(0))), SUMMARY_COLS),
    stringsAsFactors = FALSE)
}

# Build the per-package summary. The rolling windows (total_1d/7d/30d, cnt_total)
# come straight from MirrorCache's own counters in `stats_df` (so the summary is
# meaningful from the first run, before this pipeline has accumulated its own
# series). `trend` compares the last 30 days of the locally-accumulated daily
# series to the prior 30, so it is NULL until ~60 days of history exist. The
# summary is promote-only: origin='other' rows (not a known CRAN/Bioc package) are
# dropped before ranking, so rank_30d is dense over the in-scope survivors only.
# total_1d is NULL until MirrorCache has counted the day before the snapshot.
build_summary <- function(daily_con, stats_df, anchor_date, snapshot_date,
                          identity_df = NULL, autocran_map = NULL, day_aggregated = TRUE) {
  if (nrow(stats_df) == 0) return(empty_summary())
  base <- data.frame(
    package       = stats_df$package,
    package_lower = tolower(stats_df$package),
    id            = as.integer(stats_df$id),
    total_1d      = if (isTRUE(day_aggregated)) as.integer(stats_df$cnt_1d) else NA_integer_,
    total_7d      = as.integer(stats_df$cnt_7d),
    total_30d     = as.integer(stats_df$cnt_30d),
    cnt_total     = as.integer(stats_df$cnt_total),
    avg_daily_30d = round(as.numeric(stats_df$cnt_30d) / 30, 2),
    first_seen    = vapply(stats_df$first_seen, unix_to_date, character(1)),
    last_snapshot = snapshot_date,
    stringsAsFactors = FALSE)

  # Attach origin/canonical_name/identity_state from the ledger classification,
  # keyed by the full R-<name>. An absent identity frame or an unmatched row is an
  # honest unknown -> origin='other', which the promote-only filter below drops.
  if (is.null(identity_df) || nrow(identity_df) == 0) {
    base$origin         <- rep("other", nrow(base))
    base$canonical_name <- rep(NA_character_, nrow(base))
    base$identity_state <- rep(NA_character_, nrow(base))
  } else {
    idx <- match(base$package, identity_df$package)
    base$origin         <- identity_df$origin[idx]
    base$canonical_name <- identity_df$canonical_name[idx]
    base$identity_state <- identity_df$identity_state[idx]
    base$origin         <- ifelse(is.na(base$origin), "other", base$origin)
  }

  a  <- format(as.Date(anchor_date), "%Y-%m-%d")
  tr <- DBI::dbGetQuery(daily_con, sprintf("
    SELECT package,
      SUM(CASE WHEN date > date('%1$s','-30 days') THEN count ELSE 0 END) AS last30,
      SUM(CASE WHEN date > date('%1$s','-60 days')
                AND date <= date('%1$s','-30 days') THEN count ELSE 0 END) AS prev30
    FROM autoobs_downloads_daily GROUP BY package", a))

  m <- merge(base, tr, by = "package", all.x = TRUE)
  m$trend <- ifelse(!is.na(m$prev30) & m$prev30 > 0,
                    round((m$last30 / m$prev30 - 1) * 100, 2), NA_real_)

  # Promote only in-scope packages: drop origin='other' (the R-base runtime,
  # -devel/-debuginfo subpackages, distro-shared RPMs, and any R-* the ledger does
  # not know) BEFORE ranking, so ranks are dense over the in-scope survivors.
  m <- m[m$origin %in% c("cran", "bioc"), , drop = FALSE]
  if (nrow(m) == 0) return(empty_summary())

  m$rank_30d   <- as.integer(rank(-ifelse(is.na(m$total_30d), 0L, m$total_30d), ties.method = "min"))
  m$autocran_only <- if (is.null(autocran_map) || nrow(autocran_map) == 0) NA_integer_
    else as.integer(autocran_map$autocran_only[match(m$package, autocran_map$package)])
  m <- m[order(m$rank_30d, m$package), , drop = FALSE]
  rownames(m) <- NULL
  m[SUMMARY_COLS]
}

# Trailing-window rows of the daily series, for autoobs-downloads-recent.db.
extract_recent <- function(con, today, window_days) {
  cutoff <- format(as.Date(today) - as.integer(window_days), "%Y-%m-%d")
  DBI::dbGetQuery(con, sprintf("
    SELECT package, date, count FROM autoobs_downloads_daily
     WHERE date >= '%s' ORDER BY package, date", cutoff))
}

# All daily rows for a calendar year.
extract_year <- function(con, year) {
  yp <- sprintf("%04d", as.integer(year))
  DBI::dbGetQuery(con, sprintf("
    SELECT package, date, count FROM autoobs_downloads_daily
     WHERE substr(date,1,4) = '%s' ORDER BY package, date", yp))
}

coverage <- function(rows) {
  if (nrow(rows) == 0) return(list(rows = 0L, date_min = NA, date_max = NA))
  list(rows = nrow(rows), date_min = min(rows$date), date_max = max(rows$date))
}

merge_shard_coverage <- function(prev, updates) {
  out <- prev %||% list()
  for (k in names(updates)) out[[k]] <- updates[[k]]
  out
}

# autoobs_runs: one row per run, heartbeats included. The column list drives the
# DDL, the typed empty frame and the fill-in of columns an older table lacks.
RUNS_SCHEMA <- c(
  run_id             = "INTEGER PRIMARY KEY",
  run_at             = "TEXT",
  snapshot_date      = "TEXT NOT NULL",
  source             = "TEXT NOT NULL",
  outcome            = "TEXT NOT NULL",
  reason             = "TEXT",
  repos_listed       = "INTEGER",
  names_listed       = "INTEGER",
  ids_cached         = "INTEGER",
  ids_new            = "INTEGER",
  stats_requested    = "INTEGER",
  stats_responded    = "INTEGER",
  stats_non_na       = "INTEGER",
  pos_today          = "INTEGER",
  pos_1d             = "INTEGER",
  pos_7d             = "INTEGER",
  pos_30d            = "INTEGER",
  pos_total          = "INTEGER",
  sum_1d             = "INTEGER",
  sum_7d             = "INTEGER",
  sum_30d            = "INTEGER",
  day_aggregated     = "INTEGER",
  window_end         = "TEXT",
  days_filled        = "INTEGER",
  fill_rejected      = "INTEGER",
  window_residual    = "INTEGER",
  in_scope           = "INTEGER",
  counters_prior     = "TEXT",
  counters_published = "INTEGER")

runs_table_ddl <- function() {
  sprintf("CREATE TABLE autoobs_runs (\n  %s)",
          paste(names(RUNS_SCHEMA), RUNS_SCHEMA, collapse = ",\n  "))
}

# Coerce any frame to the autoobs_runs columns, in order, with NA for absent ones.
normalize_runs <- function(df) {
  n <- nrow(df)
  cols <- lapply(names(RUNS_SCHEMA), function(col) {
    v <- if (col %in% colnames(df)) df[[col]] else rep(NA, n)
    if (startsWith(RUNS_SCHEMA[[col]], "INTEGER")) as.integer(v) else as.character(v)
  })
  as.data.frame(stats::setNames(cols, names(RUNS_SCHEMA)), stringsAsFactors = FALSE)
}

read_runs <- function(path) {
  if (!file.exists(path)) return(normalize_runs(data.frame()))
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  if (!"autoobs_runs" %in% DBI::dbListTables(con)) return(normalize_runs(data.frame()))
  normalize_runs(DBI::dbReadTable(con, "autoobs_runs"))
}

write_runs <- function(path, runs) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "DROP TABLE IF EXISTS autoobs_runs")
    DBI::dbExecute(con, runs_table_ddl())
    if (nrow(runs) > 0)
      DBI::dbWriteTable(con, "autoobs_runs", normalize_runs(runs), append = TRUE)
  })
  invisible(nrow(runs))
}

# Prior rows plus this run's row; a repeated run_id keeps the newer row.
merge_runs <- function(prev, new) {
  all <- rbind(normalize_runs(prev), normalize_runs(new))
  all <- all[!duplicated(all$run_id, fromLast = TRUE), , drop = FALSE]
  all <- all[order(all$run_id), , drop = FALSE]
  rownames(all) <- NULL
  all
}

run_row <- function(rec) normalize_runs(as.data.frame(rec, stringsAsFactors = FALSE))

# Per-counter positives and sums for the run record. MirrorCache reports a day
# only once it has aggregated it, so any positive cnt_1d means S-1 is counted.
counter_stats <- function(stats_df) {
  pos <- function(x) as.integer(sum(x > 0, na.rm = TRUE))
  tot <- function(x) as.integer(sum(as.numeric(x), na.rm = TRUE))
  list(pos_today = pos(stats_df$cnt_today), pos_1d = pos(stats_df$cnt_1d),
       pos_7d = pos(stats_df$cnt_7d), pos_30d = pos(stats_df$cnt_30d),
       pos_total = pos(stats_df$cnt_total),
       sum_1d = tot(stats_df$cnt_1d), sum_7d = tot(stats_df$cnt_7d),
       sum_30d = tot(stats_df$cnt_30d),
       day_aggregated = as.integer(any(stats_df$cnt_1d > 0, na.rm = TRUE)))
}

# Last day inside this run's windows: S-1 once MirrorCache has aggregated it, else S-2.
window_end_for <- function(snapshot_date, day_aggregated) {
  format(as.Date(snapshot_date) - if (isTRUE(as.logical(day_aggregated))) 1L else 2L, "%Y-%m-%d")
}

COUNTERS_DDL <- "CREATE TABLE IF NOT EXISTS autoobs_counters (
  run_id    INTEGER NOT NULL,
  package   TEXT    NOT NULL,
  cnt_today INTEGER,
  cnt_1d    INTEGER,
  cnt_7d    INTEGER,
  cnt_30d   INTEGER,
  cnt_total INTEGER,
  PRIMARY KEY (run_id, package)) WITHOUT ROWID"

empty_counters <- function() data.frame(run_id = integer(0), package = character(0),
  cnt_today = integer(0), cnt_1d = integer(0), cnt_7d = integer(0), cnt_30d = integer(0),
  cnt_total = integer(0), stringsAsFactors = FALSE)

read_counters <- function(path) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbReadTable(con, "autoobs_counters")[names(empty_counters())]
}

counters_rows <- function(stats_df, run_id) {
  s <- stats_df[!duplicated(stats_df$package), , drop = FALSE]
  data.frame(run_id = rep(as.integer(run_id), nrow(s)), package = s$package,
             cnt_today = as.integer(s$cnt_today), cnt_1d = as.integer(s$cnt_1d),
             cnt_7d = as.integer(s$cnt_7d), cnt_30d = as.integer(s$cnt_30d),
             cnt_total = as.integer(s$cnt_total), stringsAsFactors = FALSE)
}

counters_readable <- function(path) {
  if (!file.exists(path)) return(FALSE)
  isTRUE(tryCatch({
    con <- DBI::dbConnect(RSQLite::SQLite(), path, synchronous = NULL)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    identical(DBI::dbGetQuery(con, "PRAGMA quick_check")[[1]][1], "ok") &&
      "autoobs_counters" %in% DBI::dbListTables(con)
  }, error = function(e) FALSE))
}

# Append one run's rows, drop runs before keep_from (epoch seconds), and return
# the file's rows, runs and first and last run_id.
update_counters <- function(path, rows, keep_from, fresh = FALSE) {
  if (isTRUE(fresh) && file.exists(path)) unlink(path)
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "PRAGMA journal_mode=DELETE")
  DBI::dbExecute(con, COUNTERS_DDL)
  DBI::dbWithTransaction(con, {
    if (nrow(rows) > 0) {
      DBI::dbExecute(con, "DELETE FROM autoobs_counters WHERE run_id = ?",
                     params = list(rows$run_id[1]))
      DBI::dbWriteTable(con, "autoobs_counters", rows, append = TRUE)
    }
    DBI::dbExecute(con, "DELETE FROM autoobs_counters WHERE run_id < ?",
                   params = list(as.integer(keep_from)))
  })
  DBI::dbExecute(con, "VACUUM")
  DBI::dbGetQuery(con, "SELECT COUNT(*) AS rows, COUNT(DISTINCT run_id) AS runs,
                               MIN(run_id) AS first_run, MAX(run_id) AS last_run
                          FROM autoobs_counters")
}

# Compute the lowercase hex SHA-256 of a file's exact on-disk bytes.
#
# Uses whatever the runner already provides, in preference order:
#   1. digest  package        (if installed)
#   2. openssl package        (if installed)
#   3. sha256sum (coreutils)  - present on the ubuntu-latest CI runner
#   4. shasum -a 256 (BSD)    - macOS/local fallback
# No heavy dependency is declared: on CI (which installs only DBI, RSQLite,
# jsonlite, curl, xml2, testthat, withr, robservatory) neither digest nor openssl
# is present, so the coreutils `sha256sum` path is used. If a sibling pipeline
# already declares `digest`, that path wins automatically.
file_sha256 <- function(path) {
  if (requireNamespace("digest", quietly = TRUE)) {
    return(tolower(digest::digest(file = path, algo = "sha256")))
  }
  if (requireNamespace("openssl", quietly = TRUE)) {
    con <- file(path, open = "rb")
    on.exit(close(con), add = TRUE)
    return(tolower(as.character(openssl::sha256(con))))
  }
  sha_tool <- Sys.which("sha256sum")
  if (nzchar(sha_tool)) {
    out <- system2(sha_tool, shQuote(path), stdout = TRUE)
    return(tolower(sub("\\s.*$", "", out[1])))
  }
  shasum_tool <- Sys.which("shasum")
  if (nzchar(shasum_tool)) {
    out <- system2(shasum_tool, c("-a", "256", shQuote(path)), stdout = TRUE)
    return(tolower(sub("\\s.*$", "", out[1])))
  }
  stop("No SHA-256 backend found (need one of: digest, openssl, sha256sum, shasum)")
}

# Build the integrity / completeness core describing a finalized SQLite file.
#
# Returns a named list of TOP-LEVEL manifest fields computed from the exact
# on-disk bytes of `db_path` (call this only after the file is finalized):
#   * db_filename - basename of the file
#   * db_bytes    - byte size of the file as a double. Deliberately NOT cast
#                   to integer: R's integer range is 32-bit and overflows to
#                   NA (serialized as the string "NA") for files >= ~2 GiB.
#   * db_sha256   - lowercase hex sha256 of the file's exact bytes
#   * tables      - named list mapping each user table to its row count
#   * complete    - passed through by the caller. complete = the DB holds the
#                   full, non-partial dataset (a full rebuild each run);
#                   freshness is tracked separately via generated_at and the
#                   db_sha256 content fingerprint. A pipeline with a genuine
#                   partial/bootstrap state would derive this instead of
#                   hardcoding it.
# Lets a downstream merge content-verify the asset it pulls and confirm the
# expected tables/rows are present.
summary_integrity_core <- function(db_path, complete = TRUE) {
  stopifnot(file.exists(db_path))

  con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
  tables <- tryCatch({
    tbl_names <- DBI::dbGetQuery(con, "
      SELECT name FROM sqlite_master
       WHERE type = 'table' AND name NOT LIKE 'sqlite_%'
       ORDER BY name")$name

    stats::setNames(
      lapply(tbl_names, function(t) {
        DBI::dbGetQuery(con, sprintf('SELECT count(*) AS n FROM "%s"', t))$n
      }),
      tbl_names
    )
  }, finally = DBI::dbDisconnect(con))

  # db_bytes/db_sha256 read the raw on-disk file only after the connection
  # above is closed, so no open handle or journal file skews the hash/size.
  list(
    db_filename = basename(db_path),
    db_bytes    = file.size(db_path),
    db_sha256   = file_sha256(db_path),
    tables      = tables,
    complete    = complete
  )
}

# Write data_dictionary, the descriptions kept in `csv`, into each database file
# of `paths`. A fault is a warning: it must not cost the day.
describe_files <- function(paths, csv) {
  tryCatch({
    rows <- read_dictionary(csv)
    for (path in paths) {
      con <- DBI::dbConnect(RSQLite::SQLite(), path)
      tryCatch(write_dictionary(con, rows), finally = DBI::dbDisconnect(con))
    }
  }, error = function(e) {
    cat("::warning::data_dictionary not written: ", conditionMessage(e), "\n", sep = "")
  })
  invisible(NULL)
}

# `core` (optional) is a named list of TOP-LEVEL fields to merge into the manifest
# - used to attach the integrity/completeness core built by
# summary_integrity_core() (db_filename, db_bytes, db_sha256, tables, complete).
write_manifest <- function(path, obj, core = NULL) {
  if (!is.null(core)) obj <- c(obj, core)  # merge as top-level fields, not nested
  writeLines(jsonlite::toJSON(obj, auto_unbox = TRUE, pretty = TRUE, null = "null"), path)
}

# One line on the counters asset for the release body.
counters_note <- function(m) {
  if (is.null(m)) return("not yet published")
  if (isTRUE(m$published))
    return(sprintf("`%s`, %s runs over the last %s days", m$asset, m$runs, m$window_days))
  if (identical(m$prior, "download_failed"))
    return("not updated this run (the prior window could not be downloaded)")
  "not updated this run"
}

# Render the GitHub release body (markdown) from a manifest object.
write_release_notes <- function(path, manifest) {
  ts  <- function(s) if (is.null(s) || is.na(s)) "n/a" else sub("Z$", " UTC", sub("T", " ", s))
  big <- function(x) if (is.null(x) || length(x) == 0 || is.na(x)) "0" else
    formatC(as.numeric(x), format = "d", big.mark = ",")
  cs <- manifest$changed_shards
  changed <- if (length(cs) == 0) "none (source unreachable this run)" else
    paste(unlist(cs), collapse = ", ")

  lines <- c(
    "Daily per-package download statistics for the [autoCRAN](https://build.opensuse.org/project/show/devel:languages:R:autoCRAN) openSUSE Build Service project (CRAN packages built as RPMs). Counts come from the MirrorCache redirector on download.opensuse.org, which serves the binaries. See the [README](https://github.com/r-observatory/autoobs-downloads#readme) for the important name-aggregation caveat.",
    "",
    "This is a single rolling release. Assets are SQLite shards: per-year archives (`autoobs-downloads-YYYY.db`), a rolling 400-day window (`autoobs-downloads-recent.db`), and a summary-only file (`autoobs-downloads-summary.db`), alongside `manifest.json`. Each run replaces only the shards that changed.",
    "",
    "| | |",
    "|---|---|",
    sprintf("| **Last checked** | %s |", ts(manifest$last_checked)),
    sprintf("| **Source this run** | %s |", manifest$source_kind %||% "n/a"),
    sprintf("| **Latest day** | %s |", manifest$summary$latest_date %||% "n/a"),
    sprintf("| **Packages tracked** | %s |", big(manifest$summary$packages)),
    sprintf("| **autoCRAN-only (exact counts)** | %s of %s |",
            big(manifest$summary$autocran_only), big(manifest$summary$packages)),
    sprintf("| **Changed this run** | %s |", changed),
    sprintf("| **Counters asset** | %s |", counters_note(manifest$counters)),
    "",
    "> `autoobs_downloads_summary` no longer has `rank_total`, which ranked a counter that is not a lifetime total, and `total_1d` is NULL until MirrorCache has counted the day before the snapshot. **Latest day** is the newest day the series holds.",
    "",
    "> The remaining packages share an RPM name with the openSUSE distribution or another devel repo, so MirrorCache's count for them is not exclusive to autoCRAN. Filter `WHERE autocran_only = 1` (or sum only those rows) for autoCRAN-only totals.",
    "",
    "## Shard coverage",
    "",
    "| Shard | Rows | From | To |",
    "|---|---:|---|---|")
  shards <- manifest$shards %||% list()
  for (nm in sort(names(shards))) {
    s <- shards[[nm]]
    lines <- c(lines, sprintf("| `%s` | %s | %s | %s |",
      nm, big(s$rows), s$date_min %||% "n/a", s$date_max %||% "n/a"))
  }
  lines <- c(lines, "",
    "_Fetch the rolling window:_",
    "```bash",
    "gh release download current --repo r-observatory/autoobs-downloads --pattern autoobs-downloads-recent.db",
    "```")
  writeLines(lines, path)
  invisible(NULL)
}

# autoobs_days: which dates hold data. A date absent here is a hole; a date with
# no daily rows but a row here is a true zero ('upstream_missing').
DAYS_DDL <- "CREATE TABLE autoobs_days (
  date      TEXT PRIMARY KEY,
  method    TEXT NOT NULL,
  run_id    INTEGER,
  packages  INTEGER,
  downloads INTEGER)"

empty_days <- function() data.frame(date = character(0), method = character(0),
  run_id = integer(0), packages = integer(0), downloads = integer(0), stringsAsFactors = FALSE)

write_days <- function(con, days) {
  DBI::dbExecute(con, "DROP TABLE IF EXISTS autoobs_days")
  DBI::dbExecute(con, DAYS_DDL)
  if (nrow(days) > 0)
    DBI::dbWriteTable(con, "autoobs_days", days[names(empty_days())], append = TRUE)
}

# NULL when the shard predates the table, so the caller can bootstrap it.
read_days <- function(path) {
  if (!file.exists(path)) return(NULL)
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  if (!"autoobs_days" %in% DBI::dbListTables(con)) return(NULL)
  d <- DBI::dbReadTable(con, "autoobs_days")
  d$run_id <- as.integer(d$run_id); d$packages <- as.integer(d$packages)
  d$downloads <- as.integer(d$downloads)
  d[names(empty_days())]
}

# One row per date for the given daily rows.
day_rows <- function(daily, dates, method, run_id) {
  if (length(dates) == 0) return(empty_days())
  do.call(rbind, lapply(dates, function(d) {
    x <- daily$count[daily$date == d]
    data.frame(date = d, method = method, run_id = as.integer(run_id),
               packages = length(x), downloads = as.integer(sum(x)), stringsAsFactors = FALSE)
  }))
}

# Every date already in the series was stored from that run's cnt_1d.
bootstrap_days <- function(daily) {
  day_rows(daily, sort(unique(daily$date)), "cnt_1d", NA_integer_)
}

upsert_days <- function(days, new) {
  all <- rbind(new, days)
  all <- all[!duplicated(all$date), , drop = FALSE]
  all <- all[order(all$date), , drop = FALSE]
  rownames(all) <- NULL
  all
}

# One run's equations: W7 = [S-7, window_end], W30 = [S-30, window_end] and
# W30 minus W7, each a +1 per date and the matching counter per package. A run
# that did not see the day before it counted cannot tell whether window_end was
# counted either (`sure_end` FALSE), so W7 and W30 carry that day as `soft`.
# With no 7-day counts at all on such a run, W30 minus W7 carries S-8 as `soft`.
run_equations <- function(counters, snapshot_date, window_end, method = "window",
                          sure_end = TRUE, run_id = NA_integer_) {
  S <- as.Date(snapshot_date); end <- as.Date(window_end)
  w7  <- format(seq(S - 7L,  end, by = "day"))
  w30 <- format(seq(S - 30L, end, by = "day"))
  soft <- if (isTRUE(sure_end)) NULL else stats::setNames(as.integer(run_id), format(end))
  eq <- function(dates, v, soft = NULL) {
    ok <- !is.na(v)
    list(coef = stats::setNames(rep(1, length(dates)), dates), method = method, soft = soft,
         value = data.frame(package = counters$package[ok], value = as.numeric(v[ok]),
                            stringsAsFactors = FALSE))
  }
  # With no positive cnt_7d on such a run MirrorCache may be more than a week
  # behind, and then W30 minus W7 does not reach S-8 either.
  soft8 <- if (isTRUE(sure_end) || any(counters$cnt_7d > 0, na.rm = TRUE)) NULL else
    stats::setNames(as.integer(run_id), format(S - 8L))
  list(eq(w7, counters$cnt_7d, soft), eq(w30, counters$cnt_30d, soft),
       eq(setdiff(w30, w7), counters$cnt_30d - counters$cnt_7d, soft8))
}

# Per-package sum of coef x count over the given dates (0 where a package has no row).
.signed_sums <- function(daily, coef, dates, packages) {
  out <- stats::setNames(numeric(length(packages)), packages)
  sel <- daily$date %in% dates & daily$package %in% packages
  if (any(sel)) {
    w <- rowsum(daily$count[sel] * unname(coef[daily$date[sel]]), daily$package[sel])
    out[rownames(w)] <- w[, 1]
  }
  out
}

# Solve, one day at a time, every equation with exactly one unknown date and no
# date before `floor`. A negative package refuses the day; a zero day is
# 'upstream_missing', or stays unknown when it is the equation's own `soft` day.
# `since` maps known days to the run that first held them, `partial` days lack
# the `uncovered` packages, and `strict` also needs every other fully known
# equation over the day to agree. `residual` counts packages that do not add up.
solve_days <- function(eqs, daily, known, floor, run_id, strict = FALSE, since = NULL,
                       partial = character(0), uncovered = character(0)) {
  rows <- data.frame(package = character(0), date = character(0), count = integer(0),
                     stringsAsFactors = FALSE)
  days <- empty_days(); refused <- character(0)
  if (is.null(since)) since <- stats::setNames(rep(0L, length(known)), known)
  repeat {
    progress <- FALSE
    for (e in eqs) {
      d <- names(e$coef)
      if (any(d < floor)) next
      unk <- setdiff(d, known)
      if (length(unk) != 1L || unk %in% refused) next
      u <- unk
      if (!.confirmed(e, since, u)) next
      e <- .covered(e, partial, uncovered)
      if (nrow(e$value) == 0) next
      ks <- .signed_sums(rbind(daily, rows), e$coef, setdiff(d, u), e$value$package)
      cu <- (e$value$value - ks[e$value$package]) / e$coef[[u]]
      if (any(cu < 0)) { refused <- c(refused, u); next }
      # Zero on the run's unsure last day may only mean MirrorCache was late.
      if (u %in% names(e$soft) && sum(cu) == 0) next
      pos <- cu > 0
      add <- data.frame(package = e$value$package[pos], date = rep(u, sum(pos)),
                        count = as.integer(cu[pos]), stringsAsFactors = FALSE)
      method <- if (any(pos)) e$method else "upstream_missing"
      # A positive unsure day was inside that run's windows; any other day is new.
      held <- stats::setNames(if (u %in% names(e$soft)) e$soft[[u]] else .Machine$integer.max, u)
      part <- if (method == "release") c(partial, u) else partial
      if (strict && !.agrees(eqs, rbind(daily, rows, add), c(known, u), u, floor,
                             c(since, held), part, uncovered)) {
        refused <- c(refused, u); next
      }
      rows <- rbind(rows, add)
      days <- rbind(days, data.frame(date = u, method = method,
        run_id = as.integer(run_id), packages = sum(pos),
        downloads = as.integer(sum(cu)), stringsAsFactors = FALSE))
      known <- c(known, u); since <- c(since, held); partial <- part; progress <- TRUE
    }
    if (!progress) break
  }
  bad <- character(0)
  all <- rbind(daily, rows)
  for (e in eqs) {
    d <- names(e$coef)
    if (any(d < floor) || !all(d %in% known) || !.confirmed(e, since)) next
    e <- .covered(e, partial, uncovered)
    if (nrow(e$value) == 0) next
    ks <- .signed_sums(all, e$coef, d, e$value$package)
    bad <- union(bad, e$value$package[e$value$value != ks[e$value$package]])
  }
  list(rows = rows, days = days, rejected = length(unique(refused)), residual = length(bad))
}

# TRUE when every `soft` day of the equation, other than the day being solved,
# was already held when the run that assumed it read its windows.
.confirmed <- function(e, since, u = NA_character_) {
  for (i in seq_along(e$soft)) {
    s <- names(e$soft)[i]
    if (identical(s, u)) next
    if (!isTRUE(unname(since[s]) <= e$soft[[i]])) return(FALSE)
  }
  TRUE
}

# An equation over a `partial` day keeps only the packages that day covers.
.covered <- function(e, partial, uncovered) {
  if (length(uncovered) == 0 || !any(names(e$coef) %in% partial)) return(e)
  e$value <- e$value[!(e$value$package %in% uncovered), , drop = FALSE]
  e$method <- "release"
  e
}

.agrees <- function(eqs, all, known, u, floor, since, partial, uncovered) {
  for (e in eqs) {
    d <- names(e$coef)
    if (!(u %in% d) || any(d < floor) || !all(d %in% known) || !.confirmed(e, since)) next
    e <- .covered(e, partial, uncovered)
    if (nrow(e$value) == 0) next
    ks <- .signed_sums(all, e$coef, d, e$value$package)
    if (any(e$value$value != ks[e$value$package])) return(FALSE)
  }
  TRUE
}

# The run that first held each stored day: the next day's run for a cnt_1d day
# stored before run ids were kept, else the run that wrote it.
days_since <- function(days) {
  nxt <- as.integer(as.numeric(as.POSIXct(format(as.Date(days$date) + 1L), tz = "UTC")))
  stats::setNames(ifelse(is.na(days$run_id) & days$method == "cnt_1d", nxt, days$run_id), days$date)
}

# Dates of a run's 7- and 30-day windows.
.windows <- function(snapshot_date, window_end) {
  S <- as.Date(snapshot_date); end <- as.Date(window_end)
  list(cnt_7d = format(seq(S - 7L, end, by = "day")), cnt_30d = format(seq(S - 30L, end, by = "day")))
}

# The last window day of a run that did not see the day before it counted.
.soft_of <- function(run) {
  if (identical(run$day_aggregated, 1L)) return(NULL)
  stats::setNames(as.integer(run$run_id), run$window_end)
}

# For consecutive runs A and B, each window of B minus the same window of A,
# over the packages both runs counted. It leans on both runs' window ends.
diff_equations <- function(runs, counters, method = "release") {
  runs <- runs[order(runs$snapshot_date, runs$run_id), , drop = FALSE]
  if (nrow(runs) < 2L) return(list())
  out <- list()
  for (i in seq_len(nrow(runs) - 1L)) {
    a <- runs[i, ]; b <- runs[i + 1L, ]
    wa <- .windows(a$snapshot_date, a$window_end); wb <- .windows(b$snapshot_date, b$window_end)
    ca <- counters[counters$run_id == a$run_id, , drop = FALSE]
    cb <- counters[counters$run_id == b$run_id, , drop = FALSE]
    for (col in c("cnt_7d", "cnt_30d")) {
      coef <- tapply(c(rep(1, length(wb[[col]])), rep(-1, length(wa[[col]]))),
                     c(wb[[col]], wa[[col]]), sum)
      coef <- coef[coef != 0]
      if (length(coef) == 0) next
      m <- merge(cb[c("package", col)], ca[c("package", col)], by = "package")
      m <- m[!is.na(m[[2]]) & !is.na(m[[3]]), , drop = FALSE]
      out[[length(out) + 1L]] <- list(
        coef = stats::setNames(as.numeric(coef), names(coef)), method = method,
        soft = c(.soft_of(a), .soft_of(b)),
        value = data.frame(package = m$package, value = as.numeric(m[[2]] - m[[3]]),
                           stringsAsFactors = FALSE))
    }
  }
  out
}

# Every run's own windows plus the differences of consecutive runs. A day these
# fill holds only the packages the refill covers, so every equation is 'release'.
refill_equations <- function(runs, counters) {
  eqs <- list()
  for (i in seq_len(nrow(runs))) {
    cn <- counters[counters$run_id == runs$run_id[i], , drop = FALSE]
    if (nrow(cn) == 0) next
    eqs <- c(eqs, run_equations(cn, runs$snapshot_date[i], runs$window_end[i], "release",
                                sure_end = identical(runs$day_aggregated[i], 1L),
                                run_id = runs$run_id[i]))
  }
  c(eqs, diff_equations(runs, counters))
}

# An aggregated snapshot must match the stored day before it for every package;
# one that does not, or whose day before is not stored, is dropped.
validate_snapshots <- function(runs, counters, daily, known) {
  keep <- rep(TRUE, nrow(runs)); reason <- rep(NA_character_, nrow(runs))
  for (i in seq_len(nrow(runs))) {
    if (!identical(runs$day_aggregated[i], 1L)) next
    d <- format(as.Date(runs$snapshot_date[i]) - 1L)
    if (!(d %in% known)) { keep[i] <- FALSE; reason[i] <- "day before the snapshot is not stored"; next }
    c1 <- counters[counters$run_id == runs$run_id[i] & !is.na(counters$cnt_1d), c("package", "cnt_1d")]
    st <- daily[daily$date == d, , drop = FALSE]
    stored <- st$count[match(c1$package, st$package)]
    stored[is.na(stored)] <- 0L
    if (any(c1$cnt_1d != stored)) { keep[i] <- FALSE; reason[i] <- "total_1d differs from the stored day" }
  }
  list(keep = keep, reason = reason)
}

# Which packages a refill may rebuild. A snapshot without a package rebuilds its
# days without it, so a package is left out when an earlier kept snapshot holds
# it, or when the stored day before the snapshot has a row for it.
snapshot_cover <- function(runs, counters, daily) {
  left <- data.frame(package = character(0), first_snapshot = character(0),
                     missing_from = character(0), reason = character(0), stringsAsFactors = FALSE)
  if (nrow(runs) == 0) return(list(covered = character(0), left_out = left))
  runs <- runs[order(runs$snapshot_date, runs$run_id), , drop = FALSE]
  pos <- match(counters$run_id, runs$run_id)
  held <- split(pos[!is.na(pos)], counters$package[!is.na(pos)])
  first <- vapply(held, min, 1L)
  gap <- stats::setNames(rep(NA_integer_, length(held)), names(held))
  why <- stats::setNames(rep(NA_character_, length(held)), names(held))
  for (p in names(held)[lengths(held) < nrow(runs) - first + 1L]) {
    gap[[p]] <- min(setdiff(seq.int(first[[p]], nrow(runs)), held[[p]]))
    why[[p]] <- "held by an earlier snapshot"
  }
  stored <- split(daily$package, daily$date)
  for (i in which(runs$day_aggregated %in% 1L)) {
    d <- format(as.Date(runs$snapshot_date[i]) - 1L)
    late <- intersect(names(first)[first > i & is.na(gap)], stored[[d]])
    gap[late] <- i
    why[late] <- "stored on the day before"
  }
  out <- !is.na(gap)
  if (any(out)) left <- data.frame(
    package = names(held)[out], first_snapshot = runs$snapshot_date[first[out]],
    missing_from = runs$snapshot_date[gap[out]], reason = unname(why[out]), stringsAsFactors = FALSE)
  list(covered = names(held)[!out], left_out = left)
}

# The refill: validate the imported runs, then solve strictly over every run with
# counters, from 30 days before the earliest run, with every equation cut to the
# covered packages. `covered` and `skip` are an earlier refill's choices; they
# bind this one once a release day is stored.
refill_solve <- function(runs, counters, import_runs, import_counters, daily, days, run_id,
                         covered = character(0), skip = character(0)) {
  v <- validate_snapshots(import_runs, import_counters, daily, days$date)
  kept <- import_runs[v$keep, , drop = FALSE]
  kept_cn <- import_counters[import_counters$run_id %in% kept$run_id, , drop = FALSE]
  cov <- snapshot_cover(kept, kept_cn, daily)
  if (!("release" %in% days$method)) { covered <- character(0); skip <- character(0) }
  covered <- setdiff(union(covered, cov$covered), c(cov$left_out$package, skip))
  all_runs <- merge_runs(runs, kept)
  all_cn <- rbind(counters, kept_cn)
  all_cn <- all_cn[all_cn$package %in% covered, , drop = FALSE]
  all_runs <- all_runs[all_runs$run_id %in% all_cn$run_id & !is.na(all_runs$window_end), , drop = FALSE]
  res <- if (nrow(all_runs) == 0) list(rows = daily[0, ], days = empty_days(), rejected = 0L, residual = 0L)
    else solve_days(refill_equations(all_runs, all_cn), daily, days$date,
                    floor = format(min(as.Date(all_runs$snapshot_date)) - 30L),
                    run_id = run_id, strict = TRUE, since = days_since(days))
  c(res, list(kept = kept, covered = covered, left_out = cov$left_out,
              dropped = data.frame(run_id = import_runs$run_id[!v$keep],
                                   reason = v$reason[!v$keep], stringsAsFactors = FALSE)))
}

# Stops unless history.db has what the import reads.
check_history_contract <- function(con) {
  need <- stats::setNames(list(
    c("family", "tag", "snapshot_on", "outcome"),
    c("family", "tag", "series", "rows_read", "outcome", "source_as_of"),
    c("package", "total_1d", "total_7d", "total_30d", "cnt_total", "first_seen", "last_seen")),
    c("history_snapshots", "history_series_observations", HISTORY_AUTOOBS_TABLE))
  have <- DBI::dbListTables(con)
  for (t in names(need)) {
    if (!t %in% have) stop("history.db has no table ", t)
    miss <- setdiff(need[[t]], DBI::dbListFields(con, t))
    if (length(miss)) stop("history.db ", t, " lacks ", paste(miss, collapse = ", "))
  }
  n <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM history_series_observations
                              WHERE series = ? AND outcome = ?",
                       params = list(HISTORY_AUTOOBS_SERIES, HISTORY_APPLIED_OUTCOME))$n
  if (n == 0) {
    seen <- DBI::dbGetQuery(con, "SELECT DISTINCT series, outcome FROM history_series_observations")
    stop("no ", HISTORY_AUTOOBS_SERIES, "/", HISTORY_APPLIED_OUTCOME, " observations; found: ",
         paste(seen$series, seen$outcome, sep = "/", collapse = ", "))
  }
  invisible(TRUE)
}

# The autoobs summary counters each applied snapshot held, rebuilt from the
# episodes spanning its snapshot_on day.
history_autoobs_snapshots <- function(con) {
  obs <- DBI::dbGetQuery(con, "
    SELECT o.tag, o.source_as_of, o.rows_read, s.snapshot_on AS snap_day
      FROM history_series_observations o
      JOIN history_snapshots s ON s.family = o.family AND s.tag = o.tag
     WHERE o.series = ? AND o.outcome = ? AND s.outcome = ? AND o.source_as_of IS NOT NULL
     ORDER BY s.snapshot_on, o.tag",
    params = list(HISTORY_AUTOOBS_SERIES, HISTORY_APPLIED_OUTCOME, HISTORY_PROCESSED))
  lapply(seq_len(nrow(obs)), function(i) {
    rows <- DBI::dbGetQuery(con, sprintf("
      SELECT package, total_1d, total_7d, total_30d, cnt_total FROM %s
       WHERE first_seen <= ? AND last_seen >= ?", HISTORY_AUTOOBS_TABLE),
      params = list(obs$snap_day[i], obs$snap_day[i]))
    list(tag = obs$tag[i], source_as_of = obs$source_as_of[i],
         rows_read = as.integer(obs$rows_read[i]), rows = rows)
  })
}

# Synthetic runs and counters, one per autoobs snapshot date, with a log line
# per dated release.
snapshot_runs <- function(snaps) {
  runs <- list(); counters <- list(); seen <- character(0)
  log <- data.frame(tag = character(0), source_as_of = character(0), rows = integer(0),
                    outcome = character(0), reason = character(0), stringsAsFactors = FALSE)
  note <- function(sn, outcome, reason) rbind(log, data.frame(tag = sn$tag,
    source_as_of = sn$source_as_of, rows = nrow(sn$rows), outcome = outcome, reason = reason,
    stringsAsFactors = FALSE))
  for (sn in snaps) {
    if (nrow(sn$rows) != sn$rows_read) { log <- note(sn, "dropped", "episode rows differ from rows_read"); next }
    if (sn$source_as_of %in% seen) { log <- note(sn, "dropped", "same autoobs run as an earlier release"); next }
    seen <- c(seen, sn$source_as_of)
    rid <- as.integer(as.numeric(as.POSIXct(sn$source_as_of, tz = "UTC")))
    cn <- data.frame(run_id = rid, package = sn$rows$package, cnt_today = NA_integer_,
                     cnt_1d = as.integer(sn$rows$total_1d), cnt_7d = as.integer(sn$rows$total_7d),
                     cnt_30d = as.integer(sn$rows$total_30d), cnt_total = as.integer(sn$rows$cnt_total),
                     stringsAsFactors = FALSE)
    cs <- counter_stats(cn)
    runs[[length(runs) + 1L]] <- run_row(c(list(
      run_id = rid, run_at = NA_character_, snapshot_date = sn$source_as_of,
      source = paste("observatory.db", sn$tag), outcome = "ok",
      stats_non_na = nrow(cn), in_scope = nrow(cn),
      window_end = window_end_for(sn$source_as_of, cs$day_aggregated)), cs))
    counters[[length(counters) + 1L]] <- cn
    log <- note(sn, "kept", NA_character_)
  }
  list(runs = if (length(runs)) do.call(rbind, runs) else normalize_runs(data.frame()),
       counters = if (length(counters)) do.call(rbind, counters) else empty_counters(),
       log = log)
}

# What an earlier refill decided per package: covered (autoobs_packages.rebuilt
# = 1) and left out (0). Both empty when the column is not there yet.
read_rebuilt <- function(path) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  if (!"autoobs_packages" %in% DBI::dbListTables(con) ||
      !"rebuilt" %in% DBI::dbListFields(con, "autoobs_packages"))
    return(list(covered = character(0), skip = character(0)))
  r <- DBI::dbGetQuery(con, "SELECT package, rebuilt FROM autoobs_packages ORDER BY package")
  list(covered = r$package[r$rebuilt %in% 1L], skip = r$package[r$rebuilt %in% 0L])
}
