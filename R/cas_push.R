#' Send results that wait
#'
#' Results that [tar_cas_layered()] has not sent yet wait on a list in the
#' targets store. `cas_push()` sends them, several at a time. If something
#' could not be sent, also because a layer cannot be used, it stops with an
#' error at the end, and what is left stays on the list. With an empty list it
#' does nothing, so it is safe to call it always.
#'
#' @param store The targets store.
#' @param all `TRUE` compares everything that the metadata names with each
#'   layer, and sends what is missing there, for example after somebody has
#'   deleted results from a bucket.
#' @returns The number of files that were sent, invisibly.
#' @seealso [cas_status()]
#' @export
#' @examples
#' \dontrun{
#' cas_push()
#' }
cas_push <- function(store = targets::tar_config_get("store"), all = FALSE) {
  look_again()
  if (all) {
    queue_everything(store)
  }
  invisible(push(store))
}

# `skip` passes over layers that cannot be used. Otherwise that is an error.
push <- function(
  store,
  upload = c("after", "background", "now", "manual"),
  skip = FALSE,
  call = rlang::caller_env()
) {
  entries <- Filter(\(entry) entry$upload %in% upload, queue_read(store))
  results <- lapply(entries, push_layer, store = store, skip = skip)
  failed <- unlist(lapply(results, `[[`, "failed"))
  if (length(failed) > 0) {
    cli::cli_abort(
      c(
        "{length(failed)} result{?s} could not be sent. {?It stays/They stay} on the list.",
        bullets(utils::head(unique(failed), 5))
      ),
      call = call
    )
  }
  sum(vapply(results, `[[`, 0, "sent"))
}

push_layer <- function(entry, store, skip) {
  label <- layer_label(entry$layer)
  answer <- \(sent, why = "", n = 0) {
    list(sent = sent, failed = rep(paste0(label, ": ", why), n))
  }
  keys <- entry$keys
  ready <- tryCatch(usable(entry$layer, "write"), error = conditionMessage)
  if (is.character(ready)) {
    return(answer(0, ready, length(keys)))
  }
  if (!ready) {
    n <- if (skip) 0 else length(keys)
    return(answer(0, why_not(entry$layer), n))
  }

  known <- tryCatch(layer_has(entry$layer, keys), error = conditionMessage)
  if (is.character(known)) {
    return(answer(0, known, length(keys)))
  }
  unlink(file.path(entry$folder, keys[known]))
  keys <- keys[!known]

  folder <- local_folder(entry$near, store)
  there <- file.exists(file.path(folder, keys))
  lost <- keys[!there]
  if (length(lost) > 0) {
    # Results that no target uses any more can have been deleted. If others are not there,
    # something is wrong, for example a drive that is not connected.
    used <- keys_in_metadata(store) %||% lost
    unlink(file.path(entry$folder, setdiff(lost, used)))
    lost <- intersect(lost, used)
  }
  keys <- keys[there]
  files <- file.path(folder, keys)
  if (length(keys) > 0) {
    size <- format_size(sum(file.size(files)))
    cli::cli_inform("Sending {length(keys)} result{?s} ({size}) to {label}.")
  }
  problems <- send_files(
    entry$layer,
    keys,
    files,
    file.path(entry$folder, keys)
  )
  problems <- problems[!is.na(problems)]
  sent <- length(keys) - length(problems)
  lost <- rep(paste("the folder", folder, "does not have it"), length(lost))
  problems <- c(lost, problems)
  list(
    sent = sent,
    failed = if (length(problems) > 0) paste0(label, ": ", problems)
  )
}

# Send several files, in processes that {mirai} feeds if there is enough to do for them.
send_files <- function(layer, keys, files, marks) {
  # The start of a process takes as long as about 10 small files or 50 MB.
  work <- length(files) / 10 + sum(file.size(files)) / 50e6
  processes <- min(8, length(files), ceiling(work))
  tasks <- data.frame(key = keys, file = files, mark = marks)
  same <- list(layer = layer, given_up = tempfile("tarchive-given-up-"))
  on.exit(unlink(same$given_up))
  if (processes <= 1) {
    problems <- .mapply(send_file, tasks, same)
    return(as.character(unlist(problems)))
  }
  if (!mirai::daemons_set("tarchive")) {
    start_processes(processes, "tarchive", output = TRUE)
    on.exit(mirai::daemons(0, .compute = "tarchive"), add = TRUE)
  }
  results <- mirai::mirai_map(
    tasks,
    send_file,
    .args = same,
    .compute = "tarchive"
  )
  wait_for(results, "tarchive")
  vapply(
    results,
    \(x) {
      if (is.character(x$data)) x$data else "the process that sent it has ended"
    },
    ""
  )
}

queue_everything <- function(store) {
  results <- stored_results(store)
  for (use in split(results, results$repository)) {
    layers <- repository_layers(use$repository[[1]])
    near <- near_layer(layers)
    if (is.null(near)) {
      next
    }
    keys <- unique(use$data)
    keys <- keys[file.exists(file.path(local_folder(near, store), keys))]
    queue_add(store, layers, later_layers(layers), keys)
  }
}

# Results in the metadata that a store of this package holds: name, data (the key), repository
stored_results <- function(store) {
  meta <- targets::tar_meta(
    fields = c("type", "data", "repository"),
    targets_only = TRUE,
    store = store
  )
  # With `error = "null"`, a target that failed has the word "error" in place of a key.
  meta <- meta[meta$type %in% c("stem", "branch") & is_hash(meta$data), ]
  ours <- vapply(
    unique(meta$repository),
    \(x) !is.null(repository_layers(x)),
    NA
  )
  meta[meta$repository %in% names(ours)[ours], ]
}

# The keys in the metadata, NULL if there is none or if it names no target
keys_in_metadata <- function(store) {
  if (!file.exists(file.path(store, "meta", "meta"))) {
    return(NULL)
  }
  meta <- targets::tar_meta(fields = "data", targets_only = TRUE, store = store)
  if (nrow(meta) > 0) meta$data
}

# The layers in a string from tar_cas_layered(), or NULL
repository_layers <- function(repository) {
  field <- regmatches(
    repository,
    regexpr("(?<=&download=)[^&]+", repository, perl = TRUE)
  )
  if (length(field) == 0) {
    return(NULL)
  }
  call <- str2lang(rawToChar(jsonlite::base64url_dec(field)))
  if (!identical(call[[1]], quote(tarchive::cas_download))) {
    return(NULL)
  }
  # The metadata can come from somebody else, so nothing but lists of text is evaluated.
  is_plain <- \(x) {
    is.character(x) ||
      is.call(x) &&
        identical(x[[1]], quote(list)) &&
        all(vapply(as.list(x)[-1], is_plain, NA))
  }
  if (is_plain(call[[4]])) eval(call[[4]], baseenv())
}
