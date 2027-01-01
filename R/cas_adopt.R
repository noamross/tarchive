#' Take over the results of a pipeline that ran without tarchive
#'
#' A pipeline that has run without \pkg{tarchive} keeps its results in
#' `_targets/objects`. With [tar_cas_layered()] as its repository,
#' \pkg{targets} would build all of them again. `cas_adopt()` puts these files
#' into the layers under their hashes, and writes the new repository into the
#' metadata, so that nothing is built again.
#'
#' @details
#' First:
#'
#' 1. Put [tar_cas_layered()] into `_targets.R`, and set
#'    `repository = "local"` for targets that name input files of yours.
#' 2. Do **not** run [targets::tar_make()].
#' 3. Call `cas_adopt()`, which only says what it would do, then
#'    `cas_adopt(dry_run = FALSE)`.
#'
#' Afterwards:
#'
#' 1. Run [targets::tar_make()]. It builds only what was left out or has
#'    changed.
#' 2. Send the results to the layers after the first, if there are any:
#'    [cas_push()].
#' 3. If you commit `_targets/meta/meta`, commit it again. Other copies of the
#'    project can go on with the changed file.
#' 4. The files that were taken over can be deleted from `_targets/objects`.
#'    Keep what `cas_adopt()` returns, `taken <- cas_adopt(dry_run = FALSE)`,
#'    and later call
#'    `unlink(file.path("_targets/objects", taken$name[taken$adopted]))`.
#'    Delete the whole folder only if the message says so: targets with
#'    `repository = "local"` have their only copy there.
#'
#' A result is left out if its file is missing or has changed, if its target
#' failed, is no longer in the pipeline or does not use [tar_cas_layered()], if
#' the metadata names another repository than `local`, or if it is a folder or
#' several files.
#'
#' The metadata file is an internal file of \pkg{targets}. This function was
#' tried with \pkg{targets} 1.12.1. It changes only the column `repository`.
#' The file as it was is copied to
#' `_targets/meta/meta-before-cas_adopt-<time>`. To go back, copy it over
#' `_targets/meta/meta`.
#'
#' If the first layer is not a [cas_local()], the results are sent one by one
#' inside this call, which can take hours. If that fails, the metadata does not
#' change, and the next call sends only what is missing. A layer that cannot be
#' used then gets nothing, and the message names it.
#'
#' @param script The script of the pipeline.
#' @param store The targets store.
#' @param dry_run `TRUE` only says what would be done.
#' @returns A data frame with one row per result in the metadata, invisibly:
#'   `name`, `key`, `size` in bytes, `adopted` (with `dry_run = TRUE` what would
#'   be) and `reason` (`NA` if adopted).
#' @export
#' @examples
#' \dontrun{
#' cas_adopt()
#' cas_adopt(dry_run = FALSE)
#' }
cas_adopt <- function(
  script = targets::tar_config_get("script"),
  store = targets::tar_config_get("store"),
  dry_run = TRUE
) {
  look_again()
  file <- file.path(store, "meta", "meta")
  columns <- check_metadata(file, store)
  original <- read_bytes(file)
  manifest <- targets::tar_manifest(
    fields = c("name", "repository", "format"),
    script = script
  )
  repository <- rlang::set_names(manifest$repository, manifest$name)
  layers <- lapply(repository, repository_layers)
  layers <- Filter(Negate(is.null), layers)
  if (length(layers) == 0) {
    cli::cli_abort(c(
      "No target in {.file {script}} uses {.fn tar_cas_layered}.",
      i = "Put this into it first: {.code tar_option_set(repository = tarchive::tar_cas_layered(tarchive::cas_local()))}"
    ))
  }

  meta <- targets::tar_meta(
    fields = c(
      "type",
      "data",
      "repository",
      "format",
      "path",
      "parent",
      "error"
    ),
    store = store
  )
  results <- meta[meta$type %in% c("stem", "branch"), ]
  # A branch has the repository of its pattern.
  target <- ifelse(results$type == "branch", results$parent, results$name)
  files <- file.path(store, "objects", results$name)
  own <- startsWith(results$format, "file")
  files[own] <- vapply(
    results$path[own],
    \(x) if (length(x) == 1) x else NA_character_,
    ""
  )
  reason <- vapply(
    seq_len(nrow(results)),
    \(i) {
      why_left_out(
        results[i, ],
        target[[i]] %in% manifest$name,
        if (target[[i]] %in% names(layers)) repository[[target[[i]]]],
        files[[i]]
      )
    },
    ""
  )
  adopted <- is.na(reason)
  size <- ifelse(dir.exists(files), NA, file.size(files))
  out <- data.frame(
    name = results$name,
    key = results$data,
    size = size,
    adopted = adopted,
    reason = reason
  )

  total <- format_size(sum(size[adopted]))
  left_out <- left_out_bullets(out)
  if (!any(adopted)) {
    cli::cli_inform(c("There is nothing to take over.", left_out))
    return(invisible(out))
  }
  used <- layers[unique(target[adopted])]
  has_near <- vapply(used, \(x) !is.null(near_layer(x)), NA)
  has_far <- any(vapply(used[has_near], \(x) length(later_layers(x)) > 0, NA))
  mine <- unique(target[adopted & own])
  input_warning <- if (length(mine) > 0) {
    c(
      "!" = "Targets with a file format are taken over: {up_to_five(mine)}. For files that you edit yourself, set {.code repository = \"local\"}: otherwise {.pkg targets} writes the old version over your edits."
    )
  }
  if (!isFALSE(dry_run)) {
    cli::cli_inform(c(
      "Would take over {sum(adopted)} result{?s} ({total}).",
      i = if (!all(has_near)) {
        "Without {.fn cas_local} as the first layer, results are sent inside {.fn cas_adopt}, which can take long."
      },
      input_warning,
      left_out,
      i = "Set {.code dry_run = FALSE} to do it."
    ))
    return(invisible(out))
  }

  far <- adopted & target %in% names(used)[!has_near]
  missed <- send_now(
    split(which(far), repository[target[far]]),
    layers = used,
    target = target,
    keys = results$data,
    files = files,
    sizes = size
  )
  for (i in which(adopted & !far)) {
    folder <- local_folder(near_layer(used[[target[[i]]]]), store)
    local_keep(folder, results$data[[i]], files[[i]])
  }
  # Per set of layers, what the later ones still need
  for (name in names(used)[has_near]) {
    use <- used[[name]]
    keys <- results$data[adopted & target == name]
    later <- later_layers(use)
    if (length(later) > 0) {
      queue_add(store, use, later, keys)
    }
  }

  patterns <- meta$name[meta$type == "pattern" & meta$repository == "local"]
  patterns <- intersect(patterns, target[adopted])
  # Copying can take hours.
  check_metadata(file, store)
  if (!identical(read_bytes(file), original)) {
    cli::cli_abort(
      "{.file {file}} has changed since {.fn cas_adopt} read it. Call it again."
    )
  }
  copy <- write_repository(
    file,
    original,
    columns,
    rows = results[adopted, c("name", "type", "data")],
    patterns = patterns,
    repository = repository[c(target[adopted], patterns)]
  )
  objects <- file.path(store, "objects")
  kept <- manifest$name[
    manifest$repository == "local" & !startsWith(manifest$format, "file")
  ]
  advice <- if (length(kept) == 0) {
    "After a {.fn tar_make} that built nothing, {.file {objects}} can be deleted: {.code unlink(\"{objects}\", recursive = TRUE)}"
  } else {
    "{.file {objects}} must stay: it holds the results of {up_to_five(kept)}. {.code ?cas_adopt} shows how to delete only what was taken over."
  }
  cli::cli_inform(c(
    "Took over {sum(adopted)} result{?s} ({total}).",
    i = if (has_far) {
      "The layers after the first do not have them yet. {.run tarchive::cas_push()} sends them, and so does the end of the next run, except with {.code upload = \"manual\"}."
    },
    if (length(missed) > 0) {
      c(
        "!" = "Some layers did not get the results, and nothing is on the list for them:",
        bullets(missed, "*")
      )
    },
    input_warning,
    left_out,
    i = "The metadata as it was is in {.file {copy}}.",
    i = advice
  ))
  invisible(out)
}

# Returns the names of the columns. Stops if the metadata cannot be changed now.
check_metadata <- function(file, store, call = rlang::caller_env()) {
  if (!file.exists(file)) {
    cli::cli_abort(
      "{.file {store}} has no metadata of a pipeline.",
      call = call
    )
  }
  if (is_running(store)) {
    cli::cli_abort(
      c(
        "A pipeline is running with the store {.file {store}}.",
        i = "Wait until it has ended. If it does not run, call {.run targets::tar_unblock_process()}."
      ),
      call = call
    )
  }
  columns <- strsplit(readLines(file, n = 1), "|", fixed = TRUE)[[1]]
  needed <- c("name", "type", "data", "path", "format", "repository", "parent")
  missing <- setdiff(needed, columns)
  if (length(missing) > 0) {
    cli::cli_abort(
      "{.file {file}} does not have the column{?s} {.val {missing}}. This version of {.pkg targets} may not be supported.",
      call = call
    )
  }
  columns
}

# The test that targets makes before a run: the process of the last one is still there. The time of
# its start tells it from a later process with the same number.
is_running <- function(store) {
  if (!file.exists(file.path(store, "meta", "process"))) {
    return(FALSE)
  }
  process <- targets::tar_process(names = NULL, store = store)
  pid <- as.integer(process$value[process$name == "pid"])
  if (length(pid) != 1 || is.na(pid) || pid == Sys.getpid()) {
    return(FALSE)
  }
  created <- process$value[process$name == "created"]
  alive <- function() {
    started <- tryCatch(
      ps::ps_create_time(ps::ps_handle(pid)),
      error = \(e) NULL
    )
    !is.null(started) &&
      format(started, "%Y-%m-%d %H:%M:%OS6", tz = "UTC") %in% created
  }
  # Windows still lists a process that has just ended, above all while an object in this session
  # refers to it, as that of callr after tar_make().
  for (i in 1:20) {
    if (!alive()) {
      return(FALSE)
    }
    if (i == 1) {
      gc()
    }
    Sys.sleep(0.1)
  }
  TRUE
}

# Sends the results of `groups`, rows with the same layers, to the layers that do not have them.
# Returns the layers that cannot be used, with the reason.
send_now <- function(groups, layers, target, keys, files, sizes) {
  todo <- list()
  missed <- character()
  for (rows in groups) {
    use <- layers[[target[[rows[[1]]]]]]
    ready <- vapply(use, usable, NA, what = "write")
    if (!any(ready)) {
      cas_upload(keys[[rows[[1]]]], files[[rows[[1]]]], use) # stops with the reasons
    }
    missed <- c(
      missed,
      vapply(
        use[!ready],
        \(x) paste0(layer_label(x), ": ", why_not(x)),
        ""
      )
    )
    has <- lapply(use[ready], layer_has, keys[rows])
    for (j in seq_along(rows)) {
      lacking <- use[ready][!vapply(has, `[[`, NA, j)]
      if (length(lacking) > 0) {
        todo <- c(todo, list(list(row = rows[[j]], layers = lacking)))
      }
    }
  }
  if (length(todo) > 0) {
    size <- format_size(sum(sizes[vapply(todo, `[[`, 0L, "row")]))
    cli::cli_inform(
      "Sending {length(todo)} result{?s} ({size}) one by one. This can take long."
    )
  }
  for (one in todo) {
    problems <- send(one$layers, keys[[one$row]], files[[one$row]])
    if (length(problems) > 0) {
      cli::cli_abort(c("A result could not be sent.", bullets(problems)))
    }
  }
  unique(missed)
}

# NA for a result that can be taken over. `repository` is what the pipeline gives its target now,
# NULL if that is not from tar_cas_layered().
why_left_out <- function(result, in_pipeline, repository, file) {
  if (!in_pipeline) {
    "not in the pipeline any more"
  } else if (!is.na(result$error) || !is_hash(result$data)) {
    "failed or never finished"
  } else if (identical(result$repository, repository)) {
    "already in the layers of its target"
  } else if (!identical(result$repository, "local")) {
    "the metadata names another repository than local"
  } else if (is.null(repository)) {
    "its target does not use tar_cas_layered()"
  } else if (is.na(file) || dir.exists(file)) {
    "a folder or several files"
  } else if (!file.exists(file)) {
    "there is no file"
  } else if (secretbase::siphash13(file = file) != result$data) {
    "the file has changed"
  } else {
    NA_character_
  }
}

up_to_five <- function(x) {
  more <- if (length(x) > 5) paste(" and", length(x) - 5, "more")
  paste0(paste(utils::head(x, 5), collapse = ", "), more)
}

left_out_bullets <- function(out) {
  out <- out[!out$adopted, ]
  if (nrow(out) == 0) {
    return(NULL)
  }
  lines <- vapply(
    split(out$name, out$reason),
    up_to_five,
    ""
  )
  c(
    cli::format_inline("Left out {nrow(out)} result{?s}:"),
    bullets(paste0(names(lines), ": ", lines), "*")
  )
}

# Puts the new repository into the rows of `rows` and `patterns`, the last one of each name, and
# leaves every other byte as it is. `repository` has one value for each of them. Returns the path of
# the copy of the file as it was.
write_repository <- function(
  file,
  original,
  columns,
  rows,
  patterns,
  repository
) {
  text <- rawToChar(original)
  Encoding(text) <- "UTF-8"
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  # targets replaces "|" in text, so it only separates columns.
  fields <- strsplit(lines, "|", fixed = TRUE)
  column <- \(name) vapply(fields, `[`, "", match(name, columns))
  name <- column("name")
  id <- paste(name, column("type"), column("data"))
  at <- c(
    length(id) + 1 - match(paste(rows$name, rows$type, rows$data), rev(id)),
    length(name) + 1 - match(patterns, rev(name))
  )
  before <- paste0(
    "^((?:[^|]*[|]){",
    match("repository", columns) - 1,
    "})local(?=[|\r]|$)"
  )
  new <- lines
  for (i in seq_along(at)) {
    new[at[i]] <- sub(
      before,
      paste0("\\1", repository[[i]]),
      lines[at[i]],
      perl = TRUE
    )
  }
  if (anyNA(at) || any(new[at] == lines[at])) {
    cli::cli_abort(
      "{.file {file}} does not look as expected, so it was not changed."
    )
  }
  copy <- paste0(
    file,
    "-before-cas_adopt-",
    format(Sys.time(), "%Y-%m-%d-%H%M%OS3")
  )
  write_checked(original, copy)
  part <- tempfile(".meta-", dirname(file))
  on.exit(unlink(part))
  end <- if (endsWith(text, "\n")) "\n" else ""
  write_checked(charToRaw(paste0(paste(new, collapse = "\n"), end)), part)
  if (!file.rename(part, file)) {
    cli::cli_abort("Could not write {.file {file}}.")
  }
  copy
}

read_bytes <- function(file) readBin(file, "raw", file.size(file))

write_bytes <- function(x, file) writeBin(x, file)

# A full disk can leave a short file with no more than a warning.
write_checked <- function(x, file) {
  write_bytes(x, file)
  if (!isTRUE(file.size(file) == length(x))) {
    unlink(file)
    cli::cli_abort("Could not write {.file {file}}.")
  }
}
