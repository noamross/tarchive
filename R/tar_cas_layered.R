#' Keep the results of a pipeline in one or several places
#'
#' Makes a value for the argument `repository` of [targets::tar_option_set()]
#' or [targets::tar_target()]. Every result is stored under its hash, in one or
#' several layers. Name the nearest layer first.
#'
#' * **Reading:** a result comes from the first layer that has it. If a
#'   [cas_local()] comes first, it keeps a copy, and the layers between are sent
#'   one.
#' * **Writing:** a result goes into a [cas_local()] that comes first at once,
#'   and into the others when `upload` says so. Without such a folder it is sent
#'   inside the target.
#' * **Layers that cannot be used** are left out with a message, for example the
#'   GitHub Actions cache on your own computer, or a bucket without
#'   credentials. So the same definition works everywhere.
#'
#' \pkg{targets} builds everything again when the layers change, but not when
#' `upload` or the limits of a layer change. So name all layers from the beginning, also those that you
#' cannot use yet. To change layers without building again, set
#' `cue = targets::tar_cue(repository = FALSE)`. Results that are up to date
#' then stay in their old layers.
#'
#' @section Input files:
#' Set `repository = "local"` for targets that only name a file of yours, such
#' as `tar_target(data_file, "data.csv", format = "file")`. In every
#' content-addressed store, \pkg{targets} only asks whether the store has the
#' old version of the file. It would not notice your edits, and would write the
#' old version over them when a later target reads the file. Files that targets
#' make are fine, but not folders: pack a folder into one file, or return its
#' files one by one with `tarchetypes::tar_files()`.
#'
#' @section When results are sent:
#' | `upload` | Results are sent | For |
#' |---|---|---|
#' | `"after"` | at the end of [targets::tar_make()], also if a target failed | most projects |
#' | `"background"` | by a second process while the pipeline works, the rest at the end | long runs, large results |
#' | `"now"` | inside each target, which waits for it | workers on several computers, machines that can stop at any moment |
#' | `"manual"` | when you call [cas_push()] | slow or metered connections |
#'
#' With a [cas_local()] first, what could not be sent waits on a list in the
#' targets store, also if there were no credentials. [cas_push()] sends it, and
#' so does the end of the next run, except with `upload = "manual"`. An
#' upload that fails at the end cannot make `tar_make()` fail, so call
#' [cas_push()] afterwards where it matters, for example as the last step of a
#' GitHub Actions job: it stops with an error if something is left.
#'
#' Workers on computers that do not share the targets store send their results
#' at once, and fail if they cannot. For what they read they need
#' `upload = "now"`: otherwise results that were made elsewhere arrive too late.
#'
#' If you share the metadata of the pipeline (`_targets/meta/meta`), send the
#' results first. Otherwise others build again what they cannot find.
#'
#' @section Reading results outside a pipeline:
#' Since version 1.12.1, \pkg{targets} asks before `tar_read()` and `tar_load()`
#' run the code of a content-addressed store, because that code comes from the
#' metadata. In scripts, set the environment variable `TAR_ASK=false`. Use only
#' stores and metadata that you trust: reading an R object can run code.
#'
#' @section Environment variables:
#' * `TARCHIVE_OFFLINE=true`: use only the first layer, if it is a
#'   [cas_local()]. Results wait until you unset it.
#'
#' @param ... Layers, the nearest first: [cas_local()], [cas_s3()],
#'   [cas_actions_cache()], [cas_release()].
#' @param upload When to send results to the layers after the first, see below.
#'   The default is `"after"` if [cas_local()] comes first and other layers
#'   follow, otherwise `"now"`. All values but `"now"` need [cas_local()] as
#'   the first layer. It counts for all targets that use the same
#'   layers.
#' @returns A string for `repository`. It contains the definition of the
#'   layers, but no credentials.
#' @export
#' @examples
#' # In _targets.R:
#' targets::tar_option_set(
#'   repository = tar_cas_layered(
#'     cas_local(),
#'     cas_s3(bucket = "my-results")
#'   )
#' )
#' targets::tar_option_reset()
tar_cas_layered <- function(..., upload = NULL) {
  layers <- check_layers(list(...))
  limited <- Filter(\(layer) !is.null(layer$limits), list(...))
  if (length(layers) == 0) {
    cli::cli_abort("Name at least one layer, for example {.code cas_local()}.")
  }
  has_near <- !is.null(near_layer(layers))
  if (is.null(upload)) {
    upload <- if (has_near && length(layers) > 1) "after" else "now"
  }
  rlang::arg_match0(upload, c("after", "background", "now", "manual"))
  if (!has_near && upload != "now") {
    cli::cli_abort(
      "{.code upload = \"{upload}\"} needs {.fn cas_local} as the first layer, where results wait."
    )
  }
  if (targets::tar_active()) {
    prepare_run(layers, upload, limited)
  }
  fields <- repository_fields(
    layers,
    list = function(keys) keys[tarchive::cas_exists(keys, layers)]
  )
  # targets 1.12.1 leaves out `exists` beside `list`, but calls it for results that were
  # stored with other layers.
  exists <- repository_fields(
    layers,
    exists = function(key) tarchive::cas_exists(key, layers)
  )
  fields[startsWith(fields, "exists=")] <- exists[startsWith(exists, "exists=")]
  paste(fields, collapse = "&")
}

repository_fields <- function(layers, ...) {
  text <- targets::tar_repository_cas(
    upload = function(key, path) tarchive::cas_upload(key, path, layers),
    download = function(key, path) tarchive::cas_download(key, path, layers),
    consistent = TRUE,
    substitute = list(layers = layers),
    ...
  )
  strsplit(text, "&", fixed = TRUE)[[1]]
}
