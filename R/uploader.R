# Called when a process of tar_make() reads _targets.R. `limited` are the layers with limits.
prepare_run <- function(layers, upload, limited = list()) {
  look_again()
  store <- absolute_path(targets::tar_path_store())
  if (length(the$runs) == 0) {
    at_the_end(finish_run)
  }
  the$runs[[store]] <- list(
    folder = getwd(),
    limited = c(the$runs[[store]]$limited, limited)
  )
  if (is.null(near_layer(layers)) || length(layers) == 1) {
    return(invisible())
  }

  id <- paste(store, layer_id(layers))
  before <- the$uploads[[id]] %||% upload
  if (before != upload) {
    cli::cli_warn(c(
      "The same layers were named with {.code upload = \"{before}\"} and with {.code upload = \"{upload}\"}.",
      i = "The last one counts for all targets that use them."
    ))
  }
  the$uploads[[id]] <- upload
  Sys.setenv(TARCHIVE_PIPELINE = "true")
  queue_define(store, layers, upload)
  if (upload == "background" && is.null(the$uploaders[[store]])) {
    the$uploaders[[store]] <- start_uploader(store)
  }
}

# The outermost function ends with tar_make(), in a process of its own and in yours. A finalizer
# would run too late, when the objects of {mirai} are gone already.
at_the_end <- function(f) {
  do.call(on.exit, list(as.call(list(f)), add = TRUE), envir = sys.frame(1))
}

# Sends what is left, and deletes what is beyond the limits. Errors cannot stop anything here.
finish_run <- function() {
  runs <- the$runs
  the$runs <- list()
  the$uploads <- list()
  Sys.unsetenv("TARCHIVE_PIPELINE")
  folder <- getwd()
  on.exit(setwd(folder))
  report <- \(code) tryCatch(code, error = \(e) message(conditionMessage(e)))
  for (store in names(runs)) {
    setwd(runs[[store]]$folder) # the path of a layer can be relative
    if (!is.null(the$uploaders[[store]])) {
      report(stop_uploader(store))
    }
    report(push(store, c("after", "background", "now"), skip = TRUE))
    for (layer in runs[[store]]$limited) {
      report(prune(store, layer))
    }
  }
}

prune <- function(store, layer) {
  built <- targets::tar_exist_progress(store) &&
    "completed" %in% targets::tar_progress(store = store)$progress
  if (!built || !(layer$type == "local" || usable(layer, "write"))) {
    return(invisible())
  }
  if (layer$type == "local") {
    layer$path <- local_folder(layer, store)
  }
  gone <- suppressMessages(cas_purge(layer, keep = store, dry_run = FALSE))
  if (nrow(gone) > 0) {
    cli::cli_inform(
      "Deleted {nrow(gone)} old result{?s} ({format_size(sum(gone$size))}) from {layer_label(layer)}, because of its limits."
    )
  }
}

# upload = "background": one more process sends what waits while the pipeline works, for the
# pipeline's process and for its workers. {mirai} ends it together with the pipeline's process.
start_uploader <- function(store) {
  unlink(stop_file(store))
  name <- paste0("tarchive-background-", length(the$uploaders) + 1)
  start_processes(1, name)
  task <- mirai::mirai(
    run_uploader(store),
    run_uploader = run_uploader,
    store = store,
    .compute = name
  )
  list(name = name, task = task)
}

stop_file <- function(store) file.path(store, "tarchive", "stop")

run_uploader <- function(store) {
  next_try <- 0
  while (!file.exists(stop_file(store))) {
    if (clock() >= next_try) {
      # What fails keeps waiting. The process of the pipeline reports it at the end.
      result <- try(push(store, "background", skip = TRUE), silent = TRUE)
      if (inherits(result, "try-error")) {
        next_try <- clock() + 60
      }
    }
    Sys.sleep(0.2)
  }
}

stop_uploader <- function(store) {
  file.create(stop_file(store))
  uploader <- the$uploaders[[store]]
  wait_for(uploader$task, uploader$name)
  mirai::daemons(0, .compute = uploader$name)
  the$uploaders[[store]] <- NULL
  unlink(stop_file(store))
}

# {mirai} changes the random numbers of the session when it starts processes.
start_processes <- function(n, name) {
  seed <- globalenv()[[".Random.seed"]]
  mirai::daemons(n, .compute = name)
  if (is.null(seed)) {
    rm(".Random.seed", envir = globalenv())
  } else {
    assign(".Random.seed", seed, envir = globalenv())
  }
}

# Waits for tasks of {mirai}, but not for ever if all processes that could do them have ended
wait_for <- function(tasks, name) {
  started <- clock()
  seen <- FALSE
  while (mirai::unresolved(tasks)) {
    status <- mirai::status(.compute = name)
    connected <- status$connections > 0
    # The task of a process that ended counts as completed.
    seen <- seen || connected || status$mirai[["completed"]] > 0
    if (!connected && (seen || clock() - started > 60)) {
      break
    }
    Sys.sleep(0.02)
  }
}
