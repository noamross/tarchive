#' Layer: a folder
#'
#' As the first layer it makes reading fast, lets you work without a network,
#' and holds the results that still have to be sent. Several copies or branches
#' of a project can share one folder. As a later layer it can be a folder on a
#' network drive.
#'
#' @param path The folder. It is made when it is needed. For a later layer the
#'   folder around it must exist, otherwise the layer is left out: the drive
#'   may not be connected. `NULL` stands for the folder `cas` in the targets
#'   store. The path becomes part of the metadata, so use one that works on
#'   every computer, for example `"~/targets-cas"`.
#' @param max_size,max_days,max_n Optional limits: the size of the layer in
#'   bytes, the days since the last use of a result (since its upload for
#'   [cas_s3()] and [cas_release()]), and the number of results. At the end of a
#'   [targets::tar_make()] that has built something, the oldest results are
#'   deleted until the layer keeps to its limits. Results that this pipeline
#'   uses or still has to send stay in any case. You can change the limits at any
#'   time: nothing is built again. See [cas_purge()] for more.
#' @returns A layer for [tar_cas_layered()].
#' @export
#' @examples
#' cas_local()
#' cas_local("~/targets-cas", max_size = 20e9)
cas_local <- function(
  path = NULL,
  max_size = NULL,
  max_days = NULL,
  max_n = NULL
) {
  check_string(path, null = TRUE)
  new_layer(
    "local",
    path = path,
    limits = new_limits(max_size, max_days, max_n)
  )
}

# The default folder depends on the store, which can differ from call to call.
local_folder <- function(layer, store = targets::tar_path_store()) {
  layer$path %||% file.path(store, "cas")
}

local_access <- function(layer) {
  outside <- dirname(local_folder(layer))
  there <- dir.exists(outside)
  list(
    read = there,
    write = there,
    why = if (!there) paste("there is no folder", outside)
  )
}

local_has <- function(layer, keys) {
  file.exists(file.path(local_folder(layer), keys))
}

local_put <- function(layer, key, file) {
  local_keep(local_folder(layer), key, file)
}

local_get <- function(layer, key, file) {
  from <- file.path(local_folder(layer), key)
  if (!file.exists(from)) {
    return(FALSE)
  }
  copy_file(from, file)
  note_use(from)
  TRUE
}

# The time of a file is that of its last use, for cas_purge().
note_use <- function(file) suppressWarnings(Sys.setFileTime(file, Sys.time()))

local_list <- function(layer) {
  folder <- local_folder(layer)
  keys <- list.files(folder)
  info <- file.info(file.path(folder, keys), extra_cols = FALSE)
  data.frame(key = keys, size = info$size, time = info$mtime)
}

local_delete <- function(layer, keys) {
  files <- file.path(local_folder(layer), keys)
  unlink(files)
  if (any(file.exists(files))) {
    stop("Could not delete ", files[file.exists(files)][[1]])
  }
}

# Files appear under their name only when they are complete. Hidden, because
# targets::tar_repository_cas_local_gc() deletes other files that it does not know.
local_keep <- function(folder, key, file, move = FALSE) {
  to <- file.path(folder, key)
  if (file.exists(to)) {
    note_use(to)
    return(invisible())
  }
  dir.create(folder, showWarnings = FALSE, recursive = TRUE)
  part <- tempfile(paste0(".", key, "-"), folder)
  on.exit(unlink(part))
  if (!move || !suppressWarnings(file.rename(file, part))) {
    copy_file(file, part)
  }
  if (!suppressWarnings(file.rename(part, to)) && !file.exists(to)) {
    cli::cli_abort("Could not write {.file {to}}.")
  }
  invisible()
}

copy_file <- function(from, to) {
  copied <- suppressWarnings(file.copy(from, to, overwrite = TRUE))
  if (!copied || !identical(file.size(from), file.size(to))) {
    unlink(to)
    cli::cli_abort("Could not copy {.file {from}} to {.file {to}}.")
  }
  invisible()
}
