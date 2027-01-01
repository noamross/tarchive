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
#' 4. `_targets/objects` can be deleted:
#'    `unlink("_targets/objects", recursive = TRUE)`.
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
#' change.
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
  manifest <- targets::tar_manifest(
    fields = c("name", "repository"),
    script = script
  )
  layers <- lapply(
    rlang::set_names(manifest$repository, manifest$name),
    repository_layers
  )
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
        target[[i]] %in% names(layers),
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
  has_far <- any(vapply(used, \(x) length(later_layers(x)) > 0, NA))
  has_near <- vapply(used, \(x) !is.null(near_layer(x)), NA)
  if (!isFALSE(dry_run)) {
    cli::cli_inform(c(
      "Would take over {sum(adopted)} result{?s} ({total}).",
      i = if (!all(has_near)) {
        "Without {.fn cas_local} as the first layer, results are sent inside {.fn cas_adopt}, which can take long."
      },
      left_out,
      i = "Set {.code dry_run = FALSE} to do it."
    ))
    return(invisible(out))
  }

  now <- vapply(target, \(x) !is.null(used[[x]]) && !has_near[[x]], NA)
  now <- now & adopted
  if (any(now)) {
    cli::cli_inform(
      "Sending {sum(now)} result{?s} ({format_size(sum(size[now]))}) one by one. This can take long."
    )
  }
  for (i in which(adopted)) {
    use <- used[[target[[i]]]]
    near <- near_layer(use)
    if (is.null(near)) {
      cas_upload(results$data[[i]], files[[i]], use)
    } else {
      local_keep(local_folder(near, store), results$data[[i]], files[[i]])
    }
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
  repository <- rlang::set_names(manifest$repository, manifest$name)
  copy <- write_repository(
    file,
    columns,
    rows = results[adopted, c("name", "type", "data")],
    patterns = patterns,
    repository = repository[c(target[adopted], patterns)]
  )
  cli::cli_inform(c(
    "Took over {sum(adopted)} result{?s} ({total}).",
    i = if (has_far) {
      "The layers after the first do not have them yet. {.run tarchive::cas_push()} sends them, and so does the end of the next run, except with {.code upload = \"manual\"}."
    },
    left_out,
    i = "The metadata as it was is in {.file {copy}}.",
    i = "After a {.fn tar_make} that built nothing, {.file {file.path(store, 'objects')}} can be deleted: {.code unlink(\"{file.path(store, 'objects')}\", recursive = TRUE)}"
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
  started <- tryCatch(
    ps::ps_create_time(ps::ps_handle(pid)),
    error = \(e) NULL
  )
  !is.null(started) &&
    format(started, "%Y-%m-%d %H:%M:%OS6", tz = "UTC") %in%
      process$value[process$name == "created"]
}

# NA for a result that can be taken over
why_left_out <- function(result, in_pipeline, layered, file) {
  if (!in_pipeline) {
    "not in the pipeline any more"
  } else if (!identical(result$repository, "local")) {
    "the metadata names another repository than local"
  } else if (!layered) {
    "its target does not use tar_cas_layered()"
  } else if (!is.na(result$error) || !is_hash(result$data)) {
    "failed or never finished"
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

left_out_bullets <- function(out) {
  out <- out[!out$adopted, ]
  if (nrow(out) == 0) {
    return(NULL)
  }
  lines <- vapply(
    split(out$name, out$reason),
    \(x) {
      more <- if (length(x) > 5) paste(" and", length(x) - 5, "more")
      paste0(paste(utils::head(x, 5), collapse = ", "), more)
    },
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
write_repository <- function(file, columns, rows, patterns, repository) {
  text <- readChar(file, file.size(file), useBytes = TRUE)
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
  if (!file.copy(file, copy)) {
    cli::cli_abort("Could not write {.file {copy}}.")
  }
  part <- tempfile(".meta-", dirname(file))
  on.exit(unlink(part))
  end <- if (endsWith(text, "\n")) "\n" else ""
  writeChar(
    paste0(paste(new, collapse = "\n"), end),
    part,
    eos = NULL,
    useBytes = TRUE
  )
  if (!file.rename(part, file)) {
    cli::cli_abort("Could not write {.file {file}}.")
  }
  copy
}
