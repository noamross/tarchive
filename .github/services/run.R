# `Rscript run.R build` runs the pipeline once for each way to upload, and says how long that took.
# `Rscript run.R again` runs it on another machine, with the same metadata: nothing may be built.
again <- commandArgs(TRUE) == "again"
Sys.setenv(RUN = Sys.getenv("GITHUB_RUN_ID"))
seconds <- \(code) round(system.time(code)[["elapsed"]], 1)
report <- "| Way | Pipeline (s) | `cas_push()` afterwards (s) | Read 30 MB (s) |\n|---|---|---|---|\n"
for (upload in c("manual", "now", "after", "background")) {
  Sys.setenv(UPLOAD = upload)
  store <- paste0("store-", upload)
  made <- seconds(targets::tar_make(store = store, reporter = "silent"))
  pushed <- seconds(tarchive::cas_push(store))
  progress <- unique(targets::tar_progress(store = store)$progress)
  status <- tarchive::cas_status(store)
  print(status)
  stopifnot(
    "a result is missing in a layer" = again || all(status$stored == status$results),
    "a result is missing in the far layer" = status$stored[2] == status$results[2],
    "something was built again" = !again || progress == "skipped"
  )
  read <- seconds(large <- targets::tar_read(large, store = store))
  stopifnot(length(large) > 4e6)
  report <- paste0(report, paste("|", upload, "|", made, "|", pushed, "|", read, "|\n"))
}
if (again && Sys.getenv("STORE") == "release") {
  layer <- tarchive::cas_release("noamross/tarchive", "store-test")
  key <- targets::tar_meta(large, store = "store-manual")$data
  tarchive::cas_purge(layer, keys = key, keep = NULL, dry_run = FALSE)
  stopifnot(!tarchive::cas_exists(key, layer))
}
cat(report)
cat("### ", Sys.getenv("STORE"), ": ", commandArgs(TRUE), "\n\n", report, "\n", file = Sys.getenv("GITHUB_STEP_SUMMARY"), sep = "", append = TRUE)
