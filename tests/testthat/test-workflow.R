# The publish step is shell, so these read update.yml as text.
.wf <- function() readLines(file.path(.ao_root, ".github", "workflows", "update.yml"))

# The publish step as GitHub runs it, against the fake release of helper-publish.R.
.publish_step <- "Publish changed shards to \"current\" release"
.shards <- c("autoobs-downloads-2026.db", "autoobs-downloads-recent.db", "autoobs-downloads-summary.db")
.old <- list("autoobs-counters-recent.db" = "old counters", "autoobs-downloads-2025.db" = "last year",
             "autoobs-downloads-2026.db" = "old year", "autoobs-downloads-recent.db" = "old recent",
             "autoobs-downloads-summary.db" = "old summary", "manifest.json" = "{}")

# What update.R leaves in out/: the changed files, the counters and the manifest that names them.
.new_out <- function(changed = .shards, counters = TRUE) {
  manifest <- list(changed_shards = as.list(changed),
                   counters = list(asset = COUNTERS_ASSET, published = counters))
  c(stats::setNames(as.list(sprintf("new %s", changed)), changed),
    stats::setNames(list("new counters"), COUNTERS_ASSET),
    list("manifest.json" = as.character(jsonlite::toJSON(manifest, auto_unbox = TRUE)),
         "release_notes.md" = "notes"))
}

test_that("the counters go up first, then the changed shards, the manifest last, and then the notes", {
  gh <- local_fake_gh(.old)
  r <- run_step(.publish_step, local_checkout(.new_out()))
  expect_identical(r$status, 0L)
  expect_identical(uploads(gh$calls()), c(COUNTERS_ASSET, .shards, "manifest.json"))
  expect_setequal(gh$names(), names(.old))
  expect_equal(gh$text(COUNTERS_ASSET), "new counters")
  expect_equal(gh$text("autoobs-downloads-recent.db"), "new autoobs-downloads-recent.db")
  expect_equal(gh$text("autoobs-downloads-2025.db"), "last year")
  expect_equal(utils::tail(gh$calls(), 1L), "release edit current --notes-file out/release_notes.md")
  expect_length(grep("^release create", gh$calls()), 0L)
})

test_that("counters the run did not publish stay as they are on the release", {
  gh <- local_fake_gh(.old)
  r <- run_step(.publish_step, local_checkout(.new_out("autoobs-downloads-recent.db", counters = FALSE)))
  expect_identical(r$status, 0L)
  expect_identical(uploads(gh$calls()), c("autoobs-downloads-recent.db", "manifest.json"))
  expect_equal(gh$text(COUNTERS_ASSET), "old counters")
})

test_that("a changed shard that is not on disk is a warning, and the rest goes up", {
  gh <- local_fake_gh(.old)
  files <- .new_out()
  r <- run_step(.publish_step, local_checkout(files[names(files) != "autoobs-downloads-2026.db"]))
  expect_identical(r$status, 0L)
  expect_true("WARNING: autoobs-downloads-2026.db listed in manifest but not present on disk" %in% r$log)
  expect_identical(uploads(gh$calls()), c(COUNTERS_ASSET, .shards[-1], "manifest.json"))
  expect_equal(gh$text("autoobs-downloads-2026.db"), "old year")
})

test_that("the first run makes the release and fills it", {
  gh <- local_fake_gh(release = FALSE)
  r <- run_step(.publish_step, local_checkout(.new_out()))
  expect_identical(r$status, 0L)
  expect_length(grep("^release create current .*--notes-file out/release_notes.md", gh$calls()), 1L)
  expect_setequal(gh$names(), c(COUNTERS_ASSET, .shards, "manifest.json"))
})

test_that("an upload that fails takes nothing off the release and fails the job", {
  gh <- local_fake_gh(.old, fail = "upload-incoming-autoobs-downloads-recent.db.part")
  r <- run_step(.publish_step, local_checkout(.new_out()))
  expect_gt(r$status, 0L)
  expect_setequal(gh$names(), names(.old))
  expect_equal(gh$text("autoobs-downloads-recent.db"), "old recent")
  expect_equal(gh$text("manifest.json"), "{}")
  expect_length(grep("^release edit", gh$calls()), 0L)
})

# update.R starts a new window of counters when the release does not list the old one, and an earlier
# run may have stopped between deleting that and renaming its own.
test_that("counters an earlier run left under their temporary name are not started over", {
  left <- .old
  names(left)[1] <- "incoming-autoobs-counters-recent.db.part"
  gh <- local_fake_gh(left)
  expect_identical(run_step("Finish what an earlier run left undone", local_checkout())$status, 0L)
  expect_setequal(gh$names(), names(.old))
  expect_equal(gh$text(COUNTERS_ASSET), "old counters")

  # Without that step the publish stops before it changes anything.
  gh <- local_fake_gh(left)
  r <- run_step(.publish_step, local_checkout(.new_out()))
  expect_gt(r$status, 0L)
  expect_setequal(gh$names(), names(left))
  expect_length(uploads(gh$calls()), 0L)
  expect_equal(gh$text(names(left)[1]), "old counters")
  expect_match(r$log, "-f name=autoobs-counters-recent.db", fixed = TRUE, all = FALSE)
})

test_that("no workflow takes an old file off the release before the new one is there", {
  for (f in list.files(file.path(.ao_root, ".github", "workflows"), full.names = TRUE)) {
    expect_false(any(grepl("gh release upload|--clobber", readLines(f))), info = basename(f))
  }
})

test_that("the refill input reaches the update script", {
  wf <- .wf()
  expect_true(any(grepl("^      refill:$", wf)))
  expect_true(any(grepl("AUTOOBS_REFILL: ${{ inputs.refill }}", wf, fixed = TRUE)))
})

# The daily job runs the suite before the update. A column without a description
# must fail a pull request there, and never cost the day.
.workflow <- function(file) {
  yaml::read_yaml(normalizePath(file.path("..", "..", ".github", "workflows", file)))
}
.suite_step <- function(steps) {
  suite <- Filter(function(x) identical(x$run, "Rscript tests/testthat.R"), steps)
  expect_length(suite, 1L)
  suite[[1]]
}
.packages <- function(steps) {
  Filter(function(x) isTRUE(grepl("setup-r-dependencies", x$uses)), steps)[[1]]$with$packages
}

test_that("a missing description fails a pull request and not the daily run", {
  daily <- .workflow("update.yml")$jobs$update$steps
  expect_equal(.suite_step(daily)$env$SKIP_DICTIONARY_TEST, "true")

  wf <- .workflow("test.yml")
  on <- if (!is.null(wf[["on"]])) wf[["on"]] else wf[["TRUE"]]
  expect_setequal(names(on), c("pull_request", "push"))
  expect_equal(on$push$branches, "main")
  expect_null(.suite_step(wf$jobs$test$steps)$env)
  # The same packages as the daily job.
  expect_equal(.packages(wf$jobs$test$steps), .packages(daily))
})
