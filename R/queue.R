# What still has to be sent, as files in the targets store, so that all processes of a pipeline
# see it:
#   tarchive/<id of the layers>/layers.json     the layers, and when to send
#   tarchive/<id of the layers>/<number>/<key>  empty: the layer with this number needs this result
queue_folder <- function(store, layers, number = NULL) {
  paste(c(store, "tarchive", layer_id(layers), number), collapse = "/")
}

queue_define <- function(store, layers, upload) {
  folder <- queue_folder(store, layers)
  dir.create(folder, showWarnings = FALSE, recursive = TRUE)
  part <- tempfile(".layers-", folder)
  definition <- list(layers = layers, upload = upload)
  jsonlite::write_json(definition, part, auto_unbox = TRUE)
  file.rename(part, file.path(folder, "layers.json"))
}

queue_definition <- function(folder) {
  file <- file.path(folder, "layers.json")
  if (file.exists(file)) jsonlite::read_json(file)
}

queue_add <- function(store, layers, numbers, keys) {
  if (is.null(queue_definition(queue_folder(store, layers)))) {
    queue_define(store, layers, "now")
  }
  for (number in numbers) {
    folder <- queue_folder(store, layers, number)
    dir.create(folder, showWarnings = FALSE)
    if (!all(file.create(file.path(folder, keys), showWarnings = FALSE))) {
      cli::cli_abort("Could not write to {.file {folder}}.")
    }
  }
}

# One entry for each layer that something waits for
queue_read <- function(store) {
  folders <- list.dirs(file.path(store, "tarchive"), recursive = FALSE)
  entries <- lapply(folders, \(folder) {
    definition <- queue_definition(folder)
    lapply(seq_along(definition$layers), \(number) {
      marks <- file.path(folder, number)
      keys <- list.files(marks)
      if (length(keys) > 0) {
        list(
          near = definition$layers[[1]],
          layer = definition$layers[[number]],
          upload = definition$upload,
          folder = marks,
          keys = keys
        )
      }
    })
  })
  Filter(Negate(is.null), unlist(entries, recursive = FALSE))
}

# The process of tar_make() sends what waits, also for its workers, which inherit the variable.
# Others have to send at once, for example workers on another machine.
upload_mode <- function(store, layers) {
  if (Sys.getenv("TARCHIVE_PIPELINE") != "true") {
    return("now")
  }
  queue_definition(queue_folder(store, layers))$upload %||% "now"
}

# The layers after the first that should get a result, now or as soon as they can be used. The
# cache of GitHub Actions does not exist anywhere else.
later_layers <- function(layers) {
  on_github <- Sys.getenv("GITHUB_ACTIONS") == "true"
  Filter(
    \(i) on_github || layers[[i]]$type != "actions_cache",
    seq_along(layers)[-1]
  )
}
