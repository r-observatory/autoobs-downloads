#!/usr/bin/env Rscript
# scripts/update.R: autoobs-downloads producer.
#
# Every run enumerates the autoCRAN package names from the openSUSE repodata,
# resolves any new names to MirrorCache ids (cached across runs), fetches the
# current per-package download windows from MirrorCache, records the trailing-day
# count (cnt_1d) as one point in the per-day series, and re-exports the affected
# year shard plus the recent and summary shards. An ok run adds a row to
# autoobs_runs and, unless the prior counters asset failed to download, its raw
# counters to that asset. It also fills missed days from the 7- and 30-day
# windows (autoobs_days marks which days hold data). When MirrorCache is
# unreachable the run is a heartbeat: it records its row in the recent shard
# and leaves the series and summary as they were.
# run_update(io, out_dir) takes an injectable io for offline testing.

options(timeout = 600)

suppressPackageStartupMessages({
  library(DBI); library(RSQLite); library(jsonlite)
})

.this_file <- function() {
  for (i in rev(seq_len(sys.nframe()))) {
    of <- sys.frame(i)$ofile
    if (!is.null(of) && nzchar(of)) return(normalizePath(of))
  }
  a <- commandArgs(FALSE)
  f <- sub("^--file=", "", grep("^--file=", a, value = TRUE))
  if (length(f) == 1L && nzchar(f)) return(normalizePath(f))
  NA_character_
}
.script_dir <- { tf <- .this_file(); if (!is.na(tf)) dirname(tf) else "scripts" }
if (!exists("parse_primary_names", mode = "function")) {
  source(file.path(.script_dir, "config.R"))
  source(file.path(.script_dir, "helpers.R"))
}
if (!exists("read_dictionary", mode = "function")) source(file.path(.script_dir, "dictionary.R"))

# What each published table and column means.
DICTIONARY_CSV <- file.path(.script_dir, "..", "dictionary.csv")

iso <- function(t) format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

# Embed the summary table and the name->id cache into the recent shard, so a
# single download answers most queries and the next run can skip re-resolving ids.
# `rebuilt` says whether a refill covered the package (1), did not (0), or the
# package was first listed after it (NULL).
embed_aux <- function(recent_path, summary_df, cache_df) {
  con <- DBI::dbConnect(RSQLite::SQLite(), recent_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "DROP TABLE IF EXISTS autoobs_downloads_summary")
  DBI::dbExecute(con, summary_table_ddl("autoobs_downloads_summary"))
  if (nrow(summary_df) > 0) DBI::dbWriteTable(con, "autoobs_downloads_summary", summary_df, append = TRUE)
  DBI::dbExecute(con, "DROP TABLE IF EXISTS autoobs_packages")
  DBI::dbExecute(con, "CREATE TABLE autoobs_packages
    (package TEXT PRIMARY KEY, id INTEGER, autocran_only INTEGER,
     origin TEXT, canonical_name TEXT, identity_state TEXT, rebuilt INTEGER)")
  if (nrow(cache_df) > 0)
    DBI::dbWriteTable(con, "autoobs_packages",
      cache_df[c("package", "id", "autocran_only",
                 "origin", "canonical_name", "identity_state", "rebuilt")], append = TRUE)
}

# Download the identity assets, load the name maps, and size-gate them; returns
# the in-scope identity frame for `names`. Errors (unreachable asset or a failed
# gate) propagate so run_update decides whether to degrade or abort.
resolve_gated_identity <- function(io, names, cran_floor, bioc_floor) {
  dbs  <- io$identity_dbs()
  maps <- robservatory::load_identity(dbs$cran, dbs$bioc)
  if (!robservatory::check_size(maps$n_cran, floor = cran_floor) ||
      !robservatory::check_size(maps$n_bioc, floor = bioc_floor))
    stop("identity size gate failed (cran=", maps$n_cran, ", bioc=", maps$n_bioc, ")")
  resolve_identities(names, maps)
}

# State of the prior counters asset: "loaded", "none" (no prior window, or the
# release confirms the listed asset is gone) or "download_failed". Never stops
# the run: the counters are not the durable record.
prior_counters_state <- function(io, prev, out_dir) {
  if (is.null(prev$counters)) return("none")
  path <- file.path(out_dir, COUNTERS_ASSET)
  code <- tryCatch(io$release_download(COUNTERS_ASSET, out_dir), error = function(e) 1L)
  if (identical(as.integer(code), 0L) && counters_readable(path)) return("loaded")
  unlink(path)
  assets <- tryCatch(io$release_asset_names(), error = function(e) NULL)
  if (!is.null(assets) && !(COUNTERS_ASSET %in% assets)) return("none")
  "download_failed"
}

counters_entry <- function(prev, state, cst = NULL, window_days = COUNTERS_WINDOW_DAYS,
                           import = prev$counters$import) {
  if (identical(state, "download_failed")) {
    m <- prev$counters
    m$published <- FALSE
    m$prior <- state
    m$import <- import
    return(m)
  }
  at <- function(x) iso(as.POSIXct(as.numeric(x), origin = "1970-01-01", tz = "UTC"))
  list(asset = COUNTERS_ASSET, published = TRUE, prior = state,
       window_days = window_days, rows = cst$rows, runs = cst$runs,
       first_run = at(cst$first_run), last_run = at(cst$last_run), import = import)
}

# The imported snapshot counters a refill run needs; without them it stops before
# anything is written.
read_import <- function(io, out_dir) {
  path <- file.path(out_dir, COUNTERS_IMPORT_ASSET)
  code <- tryCatch(io$release_download(COUNTERS_IMPORT_ASSET, out_dir), error = function(e) 1L)
  if (!identical(as.integer(code), 0L) || !counters_readable(path))
    stop("refill needs ", COUNTERS_IMPORT_ASSET, " on the release; nothing was written")
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  list(runs = normalize_runs(DBI::dbReadTable(con, "autoobs_runs")),
       counters = DBI::dbReadTable(con, "autoobs_counters")[names(empty_counters())],
       sha256 = file_sha256(path))
}

run_update <- function(io, out_dir, force_full = FALSE,
                       cran_floor = CRAN_NAMES_FLOOR, bioc_floor = BIOC_NAMES_FLOOR,
                       refill = FALSE, dictionary = DICTIONARY_CSV) {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  manifest_path <- file.path(out_dir, "manifest.json")
  recent_path   <- file.path(out_dir, "autoobs-downloads-recent.db")

  if (io$release_exists()) {
    mcode <- io$release_download("manifest.json", out_dir)
    rcode <- io$release_download("autoobs-downloads-recent.db", out_dir)
    # A release exists, so the prior history and id cache must be loaded before we
    # rebuild and replace the files. If either download fails, abort rather than
    # silently treat this as a cold start and overwrite the accumulated series.
    if (!identical(as.integer(mcode), 0L) || !file.exists(manifest_path) ||
        !identical(as.integer(rcode), 0L) || !file.exists(recent_path)) {
      stop("release 'current' exists but its manifest/recent shard could not be ",
           "downloaded; aborting to protect accumulated history")
    }
  }
  prev <- if (file.exists(manifest_path))
    jsonlite::fromJSON(manifest_path, simplifyVector = FALSE) else list()
  prev_shards <- prev$shards %||% list()
  imp <- if (isTRUE(refill)) read_import(io, out_dir) else NULL

  now            <- io$now()
  snapshot_date  <- as.Date(format(now, "%Y-%m-%d", tz = "UTC"))
  snap_str       <- format(snapshot_date, "%Y-%m-%d")
  attribute_date <- format(snapshot_date - 1L, "%Y-%m-%d")  # cnt_1d ~ the day just ended
  run_id         <- as.integer(floor(as.numeric(now)))
  rec            <- list(run_id = run_id, run_at = iso(now), snapshot_date = snap_str,
                         source = "run")

  cache      <- data.frame(package = character(0), id = integer(0),
                           autocran_only = integer(0), origin = character(0),
                           canonical_name = character(0), identity_state = character(0),
                           rebuilt = integer(0), stringsAsFactors = FALSE)
  daily_hist <- data.frame(package = character(0), date = character(0),
                           count = integer(0), stringsAsFactors = FALSE)
  load_daily <- function(path) {
    if (!file.exists(path)) return(invisible())
    c2 <- DBI::dbConnect(RSQLite::SQLite(), path)
    on.exit(DBI::dbDisconnect(c2), add = TRUE)
    if ("autoobs_downloads_daily" %in% DBI::dbListTables(c2))
      daily_hist <<- rbind(daily_hist,
        DBI::dbGetQuery(c2, "SELECT package, date, count FROM autoobs_downloads_daily"))
  }
  runs_prev <- normalize_runs(data.frame())
  if (file.exists(recent_path)) {
    runs_prev <- read_runs(recent_path)
    rc <- DBI::dbConnect(RSQLite::SQLite(), recent_path)
    if ("autoobs_packages" %in% DBI::dbListTables(rc)) {
      cache <- DBI::dbGetQuery(rc, "SELECT * FROM autoobs_packages")
      if (!"autocran_only"  %in% names(cache)) cache$autocran_only  <- rep(NA_integer_,   nrow(cache))
      if (!"origin"         %in% names(cache)) cache$origin         <- rep(NA_character_, nrow(cache))
      if (!"canonical_name" %in% names(cache)) cache$canonical_name <- rep(NA_character_, nrow(cache))
      if (!"identity_state" %in% names(cache)) cache$identity_state <- rep(NA_character_, nrow(cache))
      if (!"rebuilt"        %in% names(cache)) cache$rebuilt        <- rep(NA_integer_,   nrow(cache))
    }
    DBI::dbDisconnect(rc)
    load_daily(recent_path)
  }
  days_prev <- read_days(recent_path)
  if (is.null(days_prev)) days_prev <- bootstrap_days(daily_hist)

  # A heartbeat only runs with a prior release, so the downloaded recent shard is
  # on disk; its row goes there and nothing else changes.
  heartbeat <- function(reason) {
    stopifnot(file.exists(recent_path))
    hb <- rec
    hb$outcome <- "heartbeat"
    hb$reason  <- reason
    write_runs(recent_path, merge_runs(runs_prev, run_row(hb)))
    out <- if (length(prev) > 0) prev else list()
    out$last_checked   <- iso(now)
    out$source_kind    <- "frozen"
    out$changed_shards <- list("autoobs-downloads-recent.db")
    if (!is.null(out$counters)) out$counters$published <- FALSE
    write_manifest(manifest_path, out)
    write_release_notes(file.path(out_dir, "release_notes.md"), out)
    message("heartbeat: ", reason)
    list(changed_shards = "autoobs-downloads-recent.db", manifest = out)
  }

  # Enumerate package names; fall back to the cached set if enumeration fails.
  names <- tryCatch(io$list_packages(), error = function(e) character(0))
  rec$names_listed <- length(names)
  rec$repos_listed <- as.integer(attr(names, "repos_listed") %||% NA_integer_)
  rec$ids_cached   <- nrow(cache)
  rec$ids_new      <- 0L
  if (length(names) == 0) names <- cache$package
  new_names <- setdiff(names, cache$package)
  if (length(new_names) > 0) {
    resolved <- tryCatch(io$resolve_ids(new_names), error = function(e) NULL)
    if (!is.null(resolved)) rec$ids_new <- sum(!is.na(resolved$id))
    if (!is.null(resolved) && nrow(resolved) > 0) {
      resolved$autocran_only  <- NA_integer_
      resolved$origin         <- NA_character_
      resolved$canonical_name <- NA_character_
      resolved$identity_state <- NA_character_
      resolved$rebuilt        <- NA_integer_
      cache <- rbind(cache, resolved[c("package", "id", "autocran_only",
                                       "origin", "canonical_name", "identity_state", "rebuilt")])
    }
  }
  cache <- cache[!duplicated(cache$package) & !is.na(cache$id), , drop = FALSE]
  if (nrow(cache) == 0) {
    if (length(prev) == 0)
      stop("no autoCRAN packages could be enumerated and no prior release exists; cannot bootstrap")
    return(heartbeat("no packages resolved"))
  }

  rec$stats_requested <- length(cache$id)
  stats <- tryCatch(io$fetch_stats(cache$id), error = function(e) NULL)
  rec$stats_responded <- if (!is.null(stats) && "responded" %in% colnames(stats))
    as.integer(sum(stats$responded, na.rm = TRUE)) else NA_integer_
  if (is.null(stats) || nrow(stats) == 0) {
    if (length(prev) == 0)
      stop("MirrorCache returned no stats and no prior release exists; cannot bootstrap")
    return(heartbeat("no stats fetched"))
  }
  stats_df <- merge(stats, cache, by = "id")
  stats_df <- stats_df[!is.na(stats_df$package), , drop = FALSE]
  # Drop rows whose counters are all NA (a transiently failed fetch). Keeping them
  # would publish NULL windows and a bottom rank for an otherwise-tracked package,
  # overwriting its real values; dropping simply leaves that package unchanged this
  # run (mc_multi already retries failures, so this is rare).
  all_na <- is.na(stats_df$cnt_1d) & is.na(stats_df$cnt_7d) &
            is.na(stats_df$cnt_30d) & is.na(stats_df$cnt_total)
  stats_df <- stats_df[!all_na, , drop = FALSE]
  rec$stats_non_na <- nrow(stats_df)
  if (nrow(stats_df) == 0) {
    if (length(prev) == 0)
      stop("MirrorCache returned only empty stats and no prior release exists; cannot bootstrap")
    return(heartbeat("all stat fetches returned empty"))
  }
  rec <- utils::modifyList(rec, counter_stats(stats_df))
  rec$window_end <- window_end_for(snap_str, rec$day_aggregated)

  # Raw counters for every package that returned numbers, in scope or not.
  counters_path  <- file.path(out_dir, COUNTERS_ASSET)
  counters_prior <- prior_counters_state(io, prev, out_dir)
  counters_keep  <- as.integer(as.numeric(as.POSIXct(
    format(snapshot_date - COUNTERS_WINDOW_DAYS + 1L, "%Y-%m-%d"), tz = "UTC")))
  cst <- NULL
  if (counters_prior != "download_failed")
    cst <- update_counters(counters_path, counters_rows(stats_df, run_id),
                           keep_from = counters_keep, fresh = counters_prior == "none")
  rec$counters_prior     <- counters_prior
  rec$counters_published <- as.integer(!is.null(cst))

  daily_today <- build_daily_rows(stats_df, attribute_date)

  # A full rebuild pulls every year shard into the history so all shards can be
  # re-exported; load_daily appends each into daily_hist.
  if (isTRUE(force_full)) {
    for (nm in names(prev_shards)) {
      if (grepl("^autoobs-downloads-[0-9]{4}\\.db$", nm)) {
        st <- io$release_download(nm, out_dir)
        if (!identical(as.integer(st), 0L) || !file.exists(file.path(out_dir, nm)))
          stop(nm, " is on the release but could not be downloaded; ",
               "stopping before it is replaced by a file that lacks its days")
        load_daily(file.path(out_dir, nm))
      }
    }
  }
  # Replace the attributed day per package, and only once MirrorCache has counted
  # it, so a rerun with failed fetches never shrinks a stored day.
  day_aggregated <- identical(rec$day_aggregated, 1L)
  if (day_aggregated) {
    have <- stats_df$package[!is.na(stats_df$cnt_1d)]
    daily_hist <- daily_hist[!(daily_hist$date == attribute_date &
                               daily_hist$package %in% have), , drop = FALSE]
  }
  daily_all <- rbind(daily_hist, daily_today)
  daily_all <- daily_all[!duplicated(daily_all[c("package", "date")]), , drop = FALSE]
  days_all  <- days_prev
  if (day_aggregated)
    days_all <- upsert_days(days_all, day_rows(daily_all, attribute_date, "cnt_1d", run_id))

  # Fill missed days from this run's windows. When the day before was not
  # counted, the last window day may not have been either (sure_end). A 'release'
  # day holds no data for packages a refill did not cover, so a window over one
  # leaves them out.
  fill <- list(rows = daily_all[0, c("package", "date", "count")], days = empty_days(),
               rejected = 0L, residual = 0L)
  if (nrow(days_all) > 0) {
    fill <- solve_days(run_equations(stats_df, snap_str, rec$window_end, "window",
                                     sure_end = day_aggregated, run_id = run_id),
                       daily_all[c("package", "date", "count")], days_all$date,
                       floor = min(days_all$date), run_id = run_id,
                       partial = days_all$date[days_all$method == "release"],
                       uncovered = cache$package[cache$rebuilt %in% 0L])
    daily_all <- rbind(daily_all[c("package", "date", "count")], fill$rows)
    days_all  <- upsert_days(days_all, fill$days)
  }
  rec$days_filled     <- nrow(fill$days)
  rec$fill_rejected   <- as.integer(fill$rejected)
  rec$window_residual <- as.integer(fill$residual)

  # Refill: rebuild past days from the imported snapshots and every run's
  # counters, over the packages every later snapshot holds.
  import_meta <- prev$counters$import
  if (!is.null(imp)) {
    real_cn <- if (!is.null(cst)) read_counters(counters_path) else counters_rows(stats_df, run_id)
    rf <- refill_solve(merge_runs(runs_prev, run_row(rec)), real_cn, imp$runs, imp$counters,
                       daily_all, days_all, run_id,
                       covered = cache$package[cache$rebuilt %in% 1L],
                       skip = cache$package[cache$rebuilt %in% 0L])
    cache$rebuilt <- as.integer(cache$package %in% rf$covered)
    daily_all <- rbind(daily_all, rf$rows)
    days_all  <- upsert_days(days_all, rf$days)
    fill$days <- rbind(fill$days, rf$days)
    runs_prev <- merge_runs(runs_prev, rf$kept)
    rec$days_filled     <- rec$days_filled + nrow(rf$days)
    rec$fill_rejected   <- rec$fill_rejected + as.integer(rf$rejected)
    rec$window_residual <- max(rec$window_residual, as.integer(rf$residual))
    rec$reason <- "refill"
    import_meta <- list(asset = COUNTERS_IMPORT_ASSET, sha256 = imp$sha256,
                        runs = nrow(imp$runs), kept = nrow(rf$kept), dropped = nrow(rf$dropped),
                        packages = length(rf$covered), left_out = nrow(rf$left_out),
                        days_filled = nrow(rf$days), refilled_at = iso(now))
    for (i in seq_len(nrow(rf$dropped)))
      message("refill dropped run ", rf$dropped$run_id[i], ": ", rf$dropped$reason[i])
    if (nrow(rf$left_out) > 0)
      message("refill left out ", nrow(rf$left_out), " packages that not every snapshot holds")
  }

  # Classify packages as autoCRAN-only vs also-shipped-elsewhere (via
  # package_locations): always for newly-seen names, and for the whole set at most
  # once per CLASSIFY_REFRESH_DAYS, since repository membership changes slowly.
  last_classified <- prev$last_classified %||% NA_character_
  refresh_due <- is.na(last_classified) || {
    age <- tryCatch(as.numeric(difftime(now,
      as.POSIXct(last_classified, tz = "UTC", format = "%Y-%m-%dT%H:%M:%SZ"),
      units = "days")), error = function(e) Inf)
    is.na(age) || age >= CLASSIFY_REFRESH_DAYS
  }
  to_classify     <- if (isTRUE(refresh_due)) cache$package else cache$package[is.na(cache$autocran_only)]
  classified_full <- isTRUE(refresh_due) && length(to_classify) == 0L
  if (length(to_classify) > 0) {
    loc <- tryCatch(io$fetch_locations(to_classify), error = function(e) NULL)
    if (!is.null(loc) && nrow(loc) > 0) {
      idx  <- match(loc$package, cache$package)
      keep <- !is.na(loc$autocran_only) & !is.na(idx)
      if (any(keep)) {
        cache$autocran_only[idx[keep]] <- loc$autocran_only[keep]
        # Stamp the weekly clock only when at least one package was actually
        # classified, so a refresh where every lookup failed is retried next run
        # instead of being silently deferred for CLASSIFY_REFRESH_DAYS.
        classified_full <- isTRUE(refresh_due)
      }
    }
  }

  # Resolve every tracked package against the shared identity ledger, size-gated.
  # On a ledger fetch error or a failed gate, degrade to the origins persisted in
  # the package cache (loaded from the prior recent shard); genuinely new names the
  # cache does not yet carry stay origin='other', identity_state NA (honest unknown,
  # never a fabricated state). A cold run (no prior release, so no cache substrate)
  # aborts rather than publish an unclassified summary.
  identity_df <- tryCatch(
    resolve_gated_identity(io, cache$package, cran_floor, bioc_floor),
    error = function(e) {
      if (length(prev) == 0)
        stop("identity ledger unavailable on a cold run (no cached origins to fall ",
             "back on); aborting rather than publish an unclassified summary: ",
             conditionMessage(e))
      message("identity unavailable (", conditionMessage(e),
              "); falling back to the cached package origins")
      data.frame(package        = cache$package,
                 origin         = ifelse(is.na(cache$origin), "other", cache$origin),
                 canonical_name = cache$canonical_name,
                 identity_state = cache$identity_state,
                 stringsAsFactors = FALSE)
    })
  # Persist the fresh classification back into the cache so embed_aux writes it and
  # the next run has a degrade substrate. autocran_only is orthogonal (count-
  # exclusivity, not origin) and is left untouched.
  midx <- match(cache$package, identity_df$package)
  cache$origin         <- identity_df$origin[midx]
  cache$canonical_name <- identity_df$canonical_name[midx]
  cache$identity_state <- identity_df$identity_state[midx]

  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  if (nrow(daily_all) > 0) {
    DBI::dbWriteTable(con, "autoobs_downloads_daily", daily_all[c("package", "date", "count")])
  } else {
    DBI::dbExecute(con, "CREATE TABLE autoobs_downloads_daily (package TEXT, date TEXT, count INTEGER)")
  }
  summary_df <- build_summary(con, stats_df, attribute_date, snap_str,
                              identity_df = identity_df, autocran_map = cache,
                              day_aggregated = day_aggregated)
  rec$in_scope <- nrow(summary_df)
  rec$outcome  <- "ok"
  runs_all     <- merge_runs(runs_prev, run_row(rec))

  years <- if (isTRUE(force_full) && nrow(daily_all) > 0)
    sort(unique(substr(daily_all$date, 1, 4))) else
    sort(unique(substr(c(attribute_date, fill$days$date), 1, 4)))
  changed_shards <- character(0); shard_updates <- list()
  for (yr in years) {
    shard <- sprintf("autoobs-downloads-%s.db", yr)
    dy <- daily_all[substr(daily_all$date, 1, 4) == yr, , drop = FALSE]
    export_shard(file.path(out_dir, shard), dy,
                 days_df = days_all[substr(days_all$date, 1, 4) == yr, , drop = FALSE])
    changed_shards <- c(changed_shards, shard)
    shard_updates[[shard]] <- coverage(dy)
  }

  win_cut <- format(snapshot_date - RECENT_WINDOW_DAYS, "%Y-%m-%d")
  r_rows  <- daily_all[daily_all$date >= win_cut, , drop = FALSE]
  export_shard(recent_path, r_rows, days_df = days_all)
  embed_aux(recent_path, summary_df, cache)
  write_runs(recent_path, runs_all)
  summary_out <- file.path(out_dir, "autoobs-downloads-summary.db")
  export_summary_shard(summary_out, summary_df)
  write_runs(summary_out, runs_all)
  changed_shards <- c(changed_shards, "autoobs-downloads-recent.db", "autoobs-downloads-summary.db")
  shard_updates[["autoobs-downloads-recent.db"]] <- coverage(r_rows)
  # What each table and column means, in every file this run uploads.
  describe_files(file.path(out_dir, c(changed_shards, if (!is.null(cst)) COUNTERS_ASSET)),
                 dictionary)

  out <- list(
    tag            = sprintf("v%s", format(now, "%Y%m%d-%H%M%S", tz = "UTC")),
    generated_at   = iso(now),
    last_checked   = iso(now),
    last_changed   = iso(now),
    source_kind    = "mirrorcache",
    project        = OBS_PROJECT,
    granularities  = list("daily"),
    last_classified = if (isTRUE(classified_full)) iso(now) else (prev$last_classified %||% NULL),
    changed_shards = as.list(changed_shards),
    shards         = merge_shard_coverage(prev_shards, shard_updates),
    counters       = counters_entry(prev, counters_prior, cst, import = import_meta),
    summary        = list(
      packages         = nrow(summary_df),
      in_scope         = nrow(summary_df),
      out_of_scope     = nrow(stats_df) - nrow(summary_df),
      raw_tracked      = nrow(stats_df),
      autocran_only    = sum(summary_df$autocran_only == 1L, na.rm = TRUE),
      latest_date      = if (nrow(days_all) > 0) max(days_all$date) else NULL,
      snapshot_date    = snap_str,
      day_aggregated   = day_aggregated,
      window_end       = rec$window_end,
      days_filled      = rec$days_filled,
      daily_rows_today = nrow(daily_today)))

  # Integrity / completeness core for the summary DB the downstream merge pulls.
  # Computed from the finalized on-disk autoobs-downloads-summary.db (exported
  # above) so db_bytes/db_sha256 describe the exact uploaded bytes.
  #
  # complete = TRUE: the DB holds the full, non-partial dataset (a full rebuild
  # each run, not an incremental/partial one). Its rolling windows
  # (total_1d/7d/30d, cnt_total) are MirrorCache's own counters and its trend
  # sits inside the always-loaded 400-day recent window, so every run is a
  # complete snapshot. Freshness is tracked separately via generated_at and the
  # db_sha256 content fingerprint. A pipeline with a genuine partial/bootstrap
  # state would derive this flag instead of hardcoding it.
  integrity_core <- summary_integrity_core(summary_out, complete = TRUE)
  write_manifest(manifest_path, out, core = integrity_core)
  write_release_notes(file.path(out_dir, "release_notes.md"), out)
  list(changed_shards = changed_shards, manifest = out)
}

with_retry <- function(expr, tries = 3L, wait = 3) {
  for (i in seq_len(tries)) {
    val <- tryCatch(force(expr), error = function(e) e)
    if (!inherits(val, "error")) return(val)
    if (i < tries) Sys.sleep(wait * i)
  }
  stop(val)
}

# Concurrent GETs against MirrorCache, capped at FETCH_POOL connections and run in
# chunks with a short gap between them, so the volunteer-run download host is not
# hammered. Returns a list aligned to `urls`: the response body string on HTTP 200,
# NULL otherwise.
mc_multi <- function(urls, pool_size = FETCH_POOL, chunk = 1000L) {
  out <- vector("list", length(urls))
  n <- length(urls)
  if (n == 0) return(out)
  run_batch <- function(idxs) {
    for (start in seq(1L, length(idxs), by = chunk)) {
      end  <- min(start + chunk - 1L, length(idxs))
      sel  <- idxs[start:end]
      pool <- curl::new_pool(total_con = pool_size, host_con = pool_size)
      for (j in sel) {
        local({
          jj <- j
          h <- curl::new_handle(useragent = USER_AGENT, timeout = 60L, connecttimeout = 20L)
          curl::handle_setopt(h, url = urls[jj])
          curl::multi_add(h,
            done = function(res) if (isTRUE(res$status_code == 200L)) out[[jj]] <<- rawToChar(res$content),
            fail = function(err) invisible(NULL),
            pool = pool)
        })
      }
      curl::multi_run(pool = pool)
      if (end < length(idxs)) Sys.sleep(0.2)
    }
  }
  run_batch(seq_len(n))
  # One retry pass over the transient failures, so a hiccup against the busy
  # redirector does not leave a tracked package with no data for the day.
  failed <- which(vapply(out, is.null, logical(1)))
  if (length(failed) > 0) { Sys.sleep(1); run_batch(failed) }
  out
}

# Whether the `current` release exists. A run that took a failed request for "no
# release" would start over and publish over the history. gh is no help there: it
# prints "release not found" also when only its first request failed. So the HTTP
# status decides: 200 is yes, and 404 is no unless gh knows the release as a
# draft. Anything else is asked again and then stops the run. `gh` takes the
# arguments and returns list(status, output).
gh_release_exists <- function(gh, repo = PUBLISH_REPO, tries = 3L, wait = 3) {
  for (i in seq_len(tries)) {
    r <- gh(c("api", "-i", sprintf("repos/%s/releases/tags/current", repo)))
    code <- regmatches(r$output, regexpr("(?<=^HTTP/\\d\\.\\d |^HTTP/\\d )\\d{3}", r$output, perl = TRUE))
    if (identical(code, "200")) return(TRUE)
    if (identical(code, "404")) {
      v <- gh(c("release", "view", "current", "--repo", repo))
      if (identical(v$status, 0L)) return(TRUE)
      if (any(grepl("release not found", v$output, fixed = TRUE))) return(FALSE)
    }
    if (i < tries) Sys.sleep(wait * i)
  }
  stop("could not tell whether the current release exists: gh exited ", r$status, ": ",
       paste(utils::tail(r$output, 2L), collapse = " "), call. = FALSE)
}

default_io <- function() {
  empty_stats <- function() data.frame(
    id = integer(0), cnt_today = integer(0), cnt_1d = integer(0), cnt_7d = integer(0),
    cnt_30d = integer(0), cnt_total = integer(0), first_seen = integer(0),
    stringsAsFactors = FALSE)

  list(
    release_exists = function() gh_release_exists(function(args) {
      out <- suppressWarnings(system2("gh", args, stdout = TRUE, stderr = TRUE))
      list(status = as.integer(attr(out, "status") %||% 0L), output = as.character(out))
    }),
    release_download = function(pattern, dir) {
      for (i in seq_len(3L)) {
        st <- suppressWarnings(system2("gh",
          c("release", "download", "current", "--repo", PUBLISH_REPO,
            "--pattern", pattern, "--dir", dir, "--clobber"),
          stdout = TRUE, stderr = TRUE))
        code <- as.integer(attr(st, "status") %||% 0L)
        if (identical(code, 0L)) return(0L)
        if (i < 3L) Sys.sleep(3 * i)
      }
      code
    },
    list_packages = function() {
      all_names <- character(0)
      n_ok <- 0L
      for (repo in AUTOCRAN_REPOS) {
        repo_url <- paste0(AUTOCRAN_REPO_BASE, "/", repo, "/")
        repomd <- tryCatch(rawToChar(with_retry(curl::curl_fetch_memory(
          paste0(repo_url, "repodata/repomd.xml"),
          handle = curl::new_handle(useragent = USER_AGENT, timeout = 60L)))$content),
          error = function(e) NULL)
        if (is.null(repomd)) { message("repomd unreachable: ", repo); next }
        href <- parse_repomd_primary_href(repomd)
        if (is.na(href)) { message("no primary href: ", repo); next }
        tf <- tempfile(fileext = ".xml.gz")
        ok <- tryCatch({ with_retry(curl::curl_download(paste0(repo_url, href), tf)); TRUE },
                       error = function(e) FALSE)
        if (!ok) { message("primary download failed: ", repo); next }
        zc <- gzfile(tf, "rt"); lines <- readLines(zc, warn = FALSE); close(zc); unlink(tf)
        n_ok <- n_ok + 1L
        all_names <- union(all_names, parse_primary_names(lines))
        message("enumerated ", repo, ": running union ", length(all_names))
      }
      all_names <- sort(unique(all_names), method = "radix")
      if (PACKAGE_LIMIT > 0L && length(all_names) > PACKAGE_LIMIT)
        all_names <- all_names[seq_len(PACKAGE_LIMIT)]
      attr(all_names, "repos_listed") <- n_ok
      all_names
    },
    resolve_ids = function(names) {
      if (length(names) == 0) return(data.frame(package = character(0), id = integer(0)))
      urls <- paste0(MIRRORCACHE_BASE, "/rest/package/",
                     vapply(names, curl::curl_escape, character(1)))
      res <- mc_multi(urls)
      ids <- vapply(res, function(x) if (is.null(x)) NA_integer_ else parse_id_response(x), integer(1))
      df  <- data.frame(package = names, id = ids, stringsAsFactors = FALSE)
      df[!is.na(df$id), , drop = FALSE]
    },
    fetch_stats = function(ids) {
      if (length(ids) == 0) return(empty_stats())
      urls   <- paste0(MIRRORCACHE_BASE, "/rest/package/", ids, "/stat_download")
      res    <- mc_multi(urls)
      parsed <- lapply(res, function(x) if (is.null(x)) parse_stat_response("") else parse_stat_response(x))
      data.frame(
        id         = as.integer(ids),
        cnt_today  = vapply(parsed, function(p) p$cnt_today,  integer(1)),
        cnt_1d     = vapply(parsed, function(p) p$cnt_1d,     integer(1)),
        cnt_7d     = vapply(parsed, function(p) p$cnt_7d,     integer(1)),
        cnt_30d    = vapply(parsed, function(p) p$cnt_30d,    integer(1)),
        cnt_total  = vapply(parsed, function(p) p$cnt_total,  integer(1)),
        first_seen = vapply(parsed, function(p) p$first_seen, integer(1)),
        responded  = as.integer(!vapply(res, is.null, logical(1))),
        stringsAsFactors = FALSE)
    },
    fetch_locations = function(names) {
      if (length(names) == 0) return(data.frame(package = character(0), autocran_only = integer(0)))
      urls <- paste0(MIRRORCACHE_BASE, "/rest/search/package_locations?package=",
                     vapply(names, curl::curl_escape, character(1)))
      res  <- mc_multi(urls)
      ao   <- vapply(res, function(x)
        if (is.null(x)) NA_integer_ else classify_autocran_only(parse_location_paths(x)), integer(1))
      data.frame(package = names, autocran_only = ao, stringsAsFactors = FALSE)
    },
    release_asset_names = function() {
      out <- suppressWarnings(system2("gh",
        c("release", "view", "current", "--repo", PUBLISH_REPO,
          "--json", "assets", "--jq", ".assets[].name"),
        stdout = TRUE, stderr = FALSE))
      if (!identical(as.integer(attr(out, "status") %||% 0L), 0L)) return(NULL)
      as.character(out)
    },
    identity_dbs = function() {
      tmp <- tempfile(); dir.create(tmp, showWarnings = FALSE)
      dl <- function(repo, db) {
        st <- suppressWarnings(system2("gh",
          c("release", "download", "current", "--repo", repo,
            "--pattern", db, "--dir", tmp, "--clobber"), stdout = FALSE, stderr = FALSE))
        p <- file.path(tmp, db)
        if (!identical(as.integer(st), 0L) || !file.exists(p))
          stop("identity asset unreachable: ", repo, "/", db)
        p
      }
      list(cran = dl(CRAN_ARCHIVE_REPO, CRAN_ARCHIVE_DB),
           bioc = dl(BIOC_META_REPO, BIOC_META_DB))
    },
    now = function() Sys.time())
}

if (sys.nframe() == 0L) {
  args       <- commandArgs(trailingOnly = TRUE)
  out_dir    <- if (length(args) >= 1) args[1] else "out"
  force_full <- tolower(Sys.getenv("AUTOOBS_FORCE_REBUILD", "")) %in% c("true", "1", "yes")
  refill     <- tolower(Sys.getenv("AUTOOBS_REFILL", "")) %in% c("true", "1", "yes")
  res <- run_update(default_io(), out_dir, force_full = force_full, refill = refill)
  cat("Changed shards:", if (length(res$changed_shards))
        paste(res$changed_shards, collapse = ", ") else "(none)", "\n")
}
