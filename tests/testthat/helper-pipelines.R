# Tests start new R processes, so they need the installed package.

hash <- \(file) secretbase::siphash13(file = file)

# A file with some content, and its key
local_object <- function(content = "content", env = parent.frame()) {
  file <- withr::local_tempfile(lines = content, .local_envir = env)
  list(file = file, key = hash(file))
}

# An empty project as working directory
local_project <- function(env = parent.frame()) {
  withr::local_dir(withr::local_tempdir(.local_envir = env), .local_envir = env)
  withr::local_envvar(
    TAR_ASK = "false",
    TARCHIVE_PIPELINE = NA,
    TARCHIVE_OFFLINE = NA,
    .local_envir = env
  )
}

# Write _targets.R from the definition of a store and a list of targets
pipeline <- function(repository, targets, ...) {
  options <- c(list(repository = substitute(repository)), rlang::exprs(...))
  script <- rlang::expr({
    library(targets)
    tar_option_set(!!!options)
    !!substitute(targets)
  })
  writeLines(vapply(as.list(script)[-1], rlang::expr_text, ""), "_targets.R")
}

make <- function(...) {
  suppressMessages(targets::tar_make(..., reporter = "silent"))
}
progress <- \(...) targets::tar_progress(...)$progress
stored <- \(folder) sort(list.files(folder))
keys_of <- function(store = "_targets") {
  meta <- targets::tar_meta(targets_only = TRUE, store = store)
  sort(unique(meta$data[
    meta$type %in% c("stem", "branch") & !is.na(meta$data)
  ]))
}
waiting <- \(store = "_targets") {
  files <- list.files(file.path(store, "tarchive"), recursive = TRUE)
  setdiff(basename(files), "layers.json")
}

# Results in the folder "near" that wait to be sent to the folder "far"
many_waiting <- function(n = 25) {
  keys <- sprintf("%016x", seq_len(n))
  dir.create("near")
  for (key in keys) {
    writeLines(key, file.path("near", key))
  }
  queue_add("_targets", list(cas_local("near"), cas_local("far")), 2, keys)
  keys
}

# A folder with files of 100, 200, 300 ... bytes, the first one the oldest: one day per file
local_layer <- function(n = 4, env = parent.frame()) {
  folder <- withr::local_tempdir(.local_envir = env)
  keys <- sprintf("%016x", seq_len(n))
  for (i in seq_len(n)) {
    writeBin(raw(100 * i), file.path(folder, keys[[i]]))
    Sys.setFileTime(
      file.path(folder, keys[[i]]),
      Sys.time() - (n - i + 0.5) * 86400
    )
  }
  writeLines("not a result", file.path(folder, "README.md"))
  list(layer = cas_local(folder), folder = folder, keys = keys)
}

purge <- \(...) suppressMessages(cas_purge(...))
