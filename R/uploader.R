# Called when a process of tar_make() reads _targets.R. `limited` are the layers with limits.
prepare_run <- function(layers, upload, limited = list()) {
  store <- absolute_path(targets::tar_path_store())
  if (length(the$runs) == 0) {
    look_again()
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

# The outermost function of {targets} reads _targets.R and runs the pipeline, in a process of its
# own and in yours. A finalizer would run too late, when the objects of {mirai} are gone already.
at_the_end <- function(f) {
  is_targets <- \(i) {
    identical(environment(sys.function(i)), asNamespace("targets"))
  }
  frame <- Position(is_targets, seq_len(sys.nframe()), nomatch = 1)
  do.call(on.exit, list(as.call(list(f)), add = TRUE), envir = sys.frame(frame))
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
    if (!has_run(store)) {
      next
    }
    report(push(store, c("after", "background", "now"), skip = TRUE))
    for (layer in runs[[store]]$limited) {
      report(prune(store, layer))
    }
  }
}

# FALSE after an error in _targets.R, or if {targets} refused this run because another process has
# the pipeline. That one has results that are not in the metadata yet.
has_run <- function(store) {
  identical(try(targets::tar_pid(store), silent = TRUE), Sys.getpid())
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
  stop_file <- file.path(store, "tarchive", paste0("stop-", Sys.getpid()))
  unlink(stop_file)
  name <- paste0("tarchive-background-", length(the$uploaders) + 1)
  start_processes(1, name)
  task <- mirai::mirai(
    run_uploader(store, stop_file),
    run_uploader = run_uploader,
    store = store,
    stop_file = stop_file,
    .compute = name
  )
  list(name = name, task = task, stop_file = stop_file)
}

run_uploader <- function(store, stop_file) {
  next_try <- 0
  while (!file.exists(stop_file)) {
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
  uploader <- the$uploaders[[store]]
  file.create(uploader$stop_file)
  wait_for(uploader$task, uploader$name)
  mirai::daemons(0, .compute = uploader$name)
  the$uploaders[[store]] <- NULL
  unlink(uploader$stop_file)
}

# {mirai} changes the random numbers of the session when it starts processes. `output` shows their
# messages here.
start_processes <- function(n, name, output = FALSE) {
  seed <- globalenv()[[".Random.seed"]]
  mirai::daemons(n, output = output, .compute = name)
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
