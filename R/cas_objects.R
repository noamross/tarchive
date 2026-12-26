#' Store and fetch single files by their hash
#'
#' \pkg{targets} calls these functions for the stores that [tar_cas_layered()]
#' defines. You can call them too, to use the same layers outside a pipeline.
#'
#' @param key,keys Hashes of the content, as \pkg{targets} computes them:
#'   `secretbase::siphash13(file = path)`.
#' @param path The file to store, or the file to write.
#' @param layers A layer such as [cas_local()], or a list of them, the nearest
#'   first.
#' @returns `cas_exists()` returns a logical vector, the others nothing.
#'   `cas_exists()` stops if a layer does not answer: otherwise \pkg{targets} would
#'   build again what is there.
#' @name cas_objects
#' @examples
#' folder <- cas_local(tempfile())
#' file <- tempfile()
#' writeLines("some content", file)
#' key <- secretbase::siphash13(file = file)
#'
#' cas_upload(key, file, folder)
#' cas_exists(c(key, "something-else"), folder)
#' cas_download(key, tempfile(), folder)
NULL

#' @rdname cas_objects
#' @export
cas_upload <- function(key, path, layers) {
  check_key(key)
  if (dir.exists(path)) {
    cli::cli_abort(c(
      "{.pkg tarchive} stores single files, and {.file {path}} is a folder.",
      i = "Return the files one by one with {.fn tarchetypes::tar_files}, or pack the folder into one file."
    ))
  }
  layers <- check_layers(layers)
  near <- near_layer(layers)
  if (is.null(near)) {
    if (!any(vapply(layers, usable, NA, what = "write"))) {
      reasons <- vapply(
        layers,
        \(x) paste0(layer_label(x), ": ", why_not(x)),
        ""
      )
      cli::cli_abort(c(
        "A result cannot be stored, because no layer can be used.",
        bullets(reasons),
        i = "With {.fn cas_local} as the first layer, results can wait."
      ))
    }
    problems <- send(layers, key, path)
    if (length(problems) > 0) {
      cli::cli_abort(c("A result could not be sent.", bullets(problems)))
    }
    return(invisible())
  }

  store <- targets::tar_path_store()
  folder <- local_folder(near, store)
  local_keep(
    folder,
    key,
    path,
    move = is_inside(path, file.path(store, "scratch"))
  )
  later <- later_layers(layers)
  if (length(later) == 0) {
    return(invisible())
  }
  queue_add(store, layers, later, key)
  if (upload_mode(store, layers) != "now") {
    return(invisible())
  }
  is_listed <- has_metadata() # otherwise nobody will read the list
  marks <- vapply(later, \(i) queue_folder(store, layers, i), "")
  problems <- send(
    layers[later],
    key,
    file.path(folder, key),
    file.path(marks, key),
    skip = Sys.getenv("TARCHIVE_PIPELINE") == "true"
  )
  if (!is_listed && length(problems) == length(later)) {
    cli::cli_abort(c(
      "A result could not be sent to any other layer, and there is no pipeline here that could do it later.",
      bullets(problems),
      i = "Workers on other computers need the same access to the layers as the pipeline."
    ))
  }
  if (length(problems) > 0) {
    cli::cli_warn(c(
      "A result was stored, but not sent to every layer.",
      bullets(problems),
      i = if (is_listed) {
        "The end of the pipeline or {.run tarchive::cas_push()} tries again."
      }
    ))
  }
  invisible()
}

# Send one file to several layers. Returns what went wrong. `marks` are the places on the list,
# which a file loses when it has arrived. `skip` says nothing about layers that cannot be used.
send <- function(layers, key, file, marks = NULL, skip = TRUE) {
  problems <- lapply(seq_along(layers), \(i) {
    layer <- layers[[i]]
    problem <- tryCatch(
      if (usable(layer, "write")) {
        send_file(key, file, layer, marks[i])
      } else if (skip) {
        NA
      } else {
        why_not(layer)
      },
      error = conditionMessage
    )
    if (!is.na(problem)) paste0(layer_label(layer), ": ", problem)
  })
  unlist(problems)
}

# Returns a message, NA if it worked. If the layer still has a fault after all attempts, the file
# `given_up` tells the calls for other results, so that they do not wait as long.
send_file <- function(key, file, layer, mark = NULL, given_up = NULL) {
  if (!is.null(given_up) && file.exists(given_up)) {
    return("not tried after that")
  }
  tryCatch(
    {
      layer_put(layer, key, file)
      unlink(mark)
      NA_character_
    },
    error = \(e) {
      if (!is.null(given_up) && inherits(e, passing_faults)) {
        file.create(given_up)
      }
      cli::ansi_strip(conditionMessage(e))
    }
  )
}

#' @rdname cas_objects
#' @export
cas_download <- function(key, path, layers) {
  check_key(key)
  layers <- check_layers(layers)
  near <- near_layer(layers)
  if (!is.null(near) && local_get(near, key, path)) {
    return(invisible())
  }
  problems <- advice <- character()
  without <- integer() # layers that should get a copy
  for (i in seq_along(layers)[if (is.null(near)) TRUE else -1]) {
    layer <- layers[[i]]
    label <- layer_label(layer)
    found <- tryCatch(
      usable(layer, "read") && layer_get(layer, key, path),
      error = \(e) paste0(label, " did not answer: ", conditionMessage(e))
    )
    if (is.character(found)) {
      problems <- c(problems, found)
      advice <- "Try again later."
    } else if (!found && !usable(layer, "read")) {
      problems <- c(
        problems,
        paste0("Cannot use ", label, ": ", why_not(layer))
      )
    } else if (!found) {
      problems <- c(problems, paste("It is not in", label))
      without <- c(without, i)
    } else if (secretbase::siphash13(file = path) != key) {
      problems <- c(problems, paste("The file in", label, "is damaged"))
      advice <- paste0(
        "Delete the damaged file, then run the pipeline again: `",
        delete_call(layer, key),
        "`"
      )
    } else {
      if (length(advice) > 0) {
        cli::cli_warn(c(
          "Had to look further for {key}.",
          bullets(problems),
          bullets(advice, "i")
        ))
      }
      if (!is.null(near)) {
        store <- targets::tar_path_store()
        local_keep(local_folder(near, store), key, path)
        without <- Filter(\(i) usable(layers[[i]], "write"), without)
        if (length(without) > 0) {
          queue_add(store, layers, without, key)
        }
      }
      return(invisible())
    }
    unlink(path)
  }
  if (length(advice) == 0) {
    advice <- if (length(layers) > 1 && !has_metadata()) {
      "Another computer may have made it and not sent it yet. With workers on several computers, set `upload = \"now\"` in tar_cas_layered()."
    } else {
      "Run the pipeline again: it builds what is missing."
    }
  }
  cli::cli_abort(c(
    "The result {key} is not available.",
    bullets(problems),
    bullets(advice, "i")
  ))
}

# Code or a command that deletes one file
delete_call <- function(layer, key) {
  if (layer$type == "actions_cache") {
    return(paste0("gh cache delete tarchive-", key))
  }
  definition <- as.call(c(
    str2lang(paste0("tarchive::cas_", layer$type)),
    layer[names(layer) != "type"]
  ))
  deparse1(rlang::expr(
    tarchive::cas_purge(
      !!definition,
      keys = !!key,
      keep = NULL,
      dry_run = FALSE
    )
  ))
}

#' @rdname cas_objects
#' @export
cas_exists <- function(keys, layers) {
  layers <- check_layers(layers)
  near <- near_layer(layers)
  found <- rep(FALSE, length(keys))
  # targets asks with NA for a target that failed before it ever had a result.
  ask <- which(is_key(keys))
  if (!is.null(near)) {
    found[ask] <- layer_has(near, keys[ask])
    # So that limits spare what a pipeline uses, also one of another project.
    note_use(file.path(local_folder(near), keys[found]))
  }
  if (!all(found[ask])) {
    ask <- ask[!keys[ask] %in% keys_of_patterns()]
  }
  for (layer in far_layers(layers)) {
    ask <- ask[!found[ask]]
    if (length(ask) == 0) {
      break
    }
    found[ask] <- tryCatch(
      if (usable(layer, "read")) layer_has(layer, keys[ask]) else FALSE,
      error = \(e) {
        cli::cli_abort(
          c(
            "Could not find out which results are in {layer_label(layer)}.",
            i = "Without an answer, {.pkg targets} would build them again. Try again later, or set the environment variable {.envvar TARCHIVE_OFFLINE} to {.val true} to go on without this layer."
          ),
          parent = e
        )
      }
    )
  }
  found
}

# FALSE for a worker on another computer than the pipeline's
has_metadata <- function() {
  dir.exists(file.path(targets::tar_path_store(), "meta"))
}

# targets also asks for the hash of a whole pattern, for which no layer has a file.
keys_of_patterns <- function() {
  store <- targets::tar_path_store()
  if (!file.exists(file.path(store, "meta", "meta"))) {
    return(NULL)
  }
  meta <- tryCatch(
    suppressWarnings(targets::tar_meta(
      fields = c("type", "data"),
      store = store
    )),
    error = \(e) NULL
  )
  meta$data[meta$type == "pattern"]
}
