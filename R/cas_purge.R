#' See and delete what a layer holds
#'
#' @description
#' Stores under hashes only grow: every new version of a result is one more
#' file. \pkg{targets} never deletes from them by itself. `cas_list()` shows what a
#' layer holds, and `cas_purge()` deletes from it.
#'
#' `cas_purge()` deletes what no pipeline in `keep` uses any more. With limits it
#' deletes only the oldest of these results, until the layer keeps to all of
#' them. Layers can also have limits of their own, which count at the end of
#' every [targets::tar_make()] that has built something, see [cas_local()].
#'
#' @details
#' Results of the pipelines in `keep` stay, and so do results that these
#' pipelines still have to send, see [cas_push()]. For a layer that others use
#' as well, name the stores of all pipelines. If you cannot, set generous
#' limits: the oldest results go first. If a pipeline needs a deleted result
#' again, it takes it from another layer or builds it again.
#'
#' The age of a result counts from its last use in a [cas_local()]: a pipeline
#' has stored, read or looked for it. In a folder that several people share,
#' only the use by the person who stored it counts. For [cas_s3()] and
#' [cas_release()] the age counts from the upload.
#'
#' The metadata of a pipeline also names targets that you have removed from it,
#' until you call [targets::tar_prune()]. It does not name the last good result
#' of a target that failed with `error = "null"`, so purge after a run without
#' errors.
#'
#' Do not purge while a pipeline that uses the layer is running: what it has
#' stored a moment ago may not be in its metadata yet.
#'
#' Services can also delete by themselves: S3 with a lifecycle rule for the
#' bucket, and the GitHub Actions cache after 7 days without use.
#'
#' @param layer One layer: [cas_local()], [cas_s3()] or [cas_release()]. What is
#'   in [cas_actions_cache()] cannot be listed or deleted here.
#' @param max_size,max_days,max_n Limits: the size of the layer in bytes, for
#'   example `20e9` for 20 GB, the age of a result in days, and the number of
#'   results. `NULL` takes the limit of the layer, if it has one. Without any
#'   limit, everything goes that is not in use.
#' @param keys Delete only these results. Find the key of a target with
#'   `targets::tar_meta(name)$data`.
#' @param keep Folders of targets stores, at least one. Results in their
#'   metadata stay. `NULL` protects nothing.
#' @param dry_run `TRUE` only says what would be deleted.
#' @returns A data frame with one row per result, the oldest first: `key`,
#'   `size` in bytes and `time`. `cas_purge()` returns, invisibly, the results
#'   that it deleted or would delete.
#' @export
#' @examples
#' folder <- cas_local(tempfile())
#' cas_list(folder)
#' \dontrun{
#' # What no target uses any more
#' cas_purge(cas_local())
#' cas_purge(cas_local(), dry_run = FALSE)
#'
#' # A folder that two copies of a project share: at most 20 GB
#' cas_purge(
#'   cas_local("~/targets-cas"),
#'   max_size = 20e9,
#'   keep = c("_targets", "../other-copy/_targets")
#' )
#'
#' # A bucket: what is older than 90 days and not used here
#' cas_purge(cas_s3("my-results"), max_days = 90)
#'
#' # One target, although the pipeline uses it
#' cas_purge(cas_local(), keys = targets::tar_meta(model)$data, keep = NULL)
#' }
cas_purge <- function(
  layer,
  max_size = NULL,
  max_days = NULL,
  max_n = NULL,
  keys = NULL,
  keep = targets::tar_config_get("store"),
  dry_run = TRUE
) {
  check_layers(layer)
  limits <- new_limits(max_size, max_days, max_n)
  limits <- utils::modifyList(as.list(layer$limits), as.list(limits))
  if (!is.null(keep) && length(keep) == 0) {
    cli::cli_abort(
      "{.arg keep} names no targets store. Set {.code keep = NULL} if nothing has to be protected."
    )
  }
  in_use <- NULL
  for (store in keep) {
    in_use <- c(in_use, keys_in_use(store))
  }
  all <- cas_list(layer)
  free <- !all$key %in% in_use
  if (!is.null(keys)) {
    free <- free & all$key %in% keys
  }
  gone <- all[beyond_limits(all, free, limits), ]
  if (!dry_run && nrow(gone) > 0) {
    layer_delete(layer, gone$key)
  }
  verb <- if (dry_run) "Would delete" else "Deleted"
  cli::cli_inform(c(
    "{verb} {nrow(gone)} result{?s} ({format_size(sum(gone$size))}) of {nrow(all)} ({format_size(sum(all$size))}) in {layer_label(layer)}.",
    i = if (dry_run && nrow(gone) > 0) {
      "Set {.code dry_run = FALSE} to delete {cli::qty(nrow(gone))}{?it/them}."
    }
  ))
  invisible(gone)
}

# Which of the results in `all`, sorted by age, have to go? Only those that are `free` can.
beyond_limits <- function(all, free, limits) {
  if (length(limits) == 0) {
    return(free)
  }
  old <- all$time < Sys.time() - (limits$max_days %||% Inf) * 86400
  gone <- free & old
  # Then the oldest ones, until the rest is small enough
  next_ones <- free & !gone
  size <- all$size * next_ones
  size_before <- cumsum(size) - size
  n_before <- cumsum(next_ones) - next_ones
  too_large <- size_before < sum(all$size[!gone]) - (limits$max_size %||% Inf)
  too_many <- n_before < sum(!gone) - (limits$max_n %||% Inf)
  gone | next_ones & (too_large | too_many)
}

#' @rdname cas_purge
#' @export
cas_list <- function(layer) {
  if (!is_layer(layer)) {
    cli::cli_abort("{.arg layer} must be one layer, such as {.fn cas_local}.")
  }
  look_again()
  access <- layer_access(layer)
  if (!access$read) {
    cli::cli_abort("Cannot use {layer_label(layer)}: {access$why}.")
  }
  all <- layer_list(layer)
  # Other files in the same place are not ours.
  all <- all[is_hash(all$key), ]
  all <- all[order(all$time), ]
  rownames(all) <- NULL
  all
}

# Results that a pipeline names in its metadata or still has to send
keys_in_use <- function(store, call = rlang::caller_env()) {
  keys <- keys_in_metadata(store)
  if (is.null(keys)) {
    cli::cli_abort(
      call = call,
      c(
        "{.file {store}} has no metadata of a pipeline, so it is unknown which results are in use.",
        i = "Name the stores of your pipelines in {.arg keep}, or set {.code keep = NULL} to protect nothing."
      )
    )
  }
  c(keys, unlist(lapply(queue_read(store), `[[`, "keys")))
}
