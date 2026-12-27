#' Layer: the cache of GitHub Actions
#'
#' For results that runs of a GitHub Actions workflow share. It needs no
#' account and no credentials, and exists only inside GitHub Actions. Elsewhere
#' the layer is left out.
#'
#' GitHub shows the address and the token of the cache only to actions, not to
#' `run` steps. This step passes them on. Put it before the step that runs R:
#'
#' ```yaml
#' - uses: actions/github-script@v9
#'   with:
#'     script: |
#'       for (const name of ['ACTIONS_RESULTS_URL', 'ACTIONS_RUNTIME_TOKEN'])
#'         core.exportVariable(name, process.env[name])
#' ```
#'
#' A run sees what earlier runs stored on its own branch, on the default branch
#' and, in a pull request, on the base branch. GitHub deletes what was not used
#' for 7 days, and the oldest entries when a repository has more than 10 GB. To
#' keep results longer, name another layer after this one.
#'
#' GitHub takes 200 new results per minute and repository. When there are more,
#' they wait, which makes the first run of a pipeline with thousands of targets
#' slow. The service has no official description, so GitHub can change it without
#' notice.
#'
#' @returns A layer for [tar_cas_layered()].
#' @export
#' @examples
#' cas_actions_cache()
cas_actions_cache <- function() new_layer("actions_cache")

actions_cache_access <- function(layer) {
  usable <- all(nzchar(Sys.getenv(c(
    "ACTIONS_RESULTS_URL",
    "ACTIONS_RUNTIME_TOKEN"
  ))))
  list(
    read = usable,
    write = usable,
    why = if (!usable) {
      if (Sys.getenv("GITHUB_ACTIONS") == "true") {
        "this step has no access to it, see `?tarchive::cas_actions_cache`"
      } else {
        "it exists only in GitHub Actions"
      }
    }
  )
}

actions_cache_request <- function(method, key, ...) {
  http_request(Sys.getenv("ACTIONS_RESULTS_URL")) |>
    httr2::req_url_path_append(
      "twirp/github.actions.results.api.v1.CacheService",
      method
    ) |>
    httr2::req_auth_bearer_token(Sys.getenv("ACTIONS_RUNTIME_TOKEN")) |>
    httr2::req_body_json(list(
      key = paste0("tarchive-", key),
      version = strrep("0", 64),
      ...
    )) |>
    # 409: there is an entry with this key
    httr2::req_error(is_error = \(response) {
      !httr2::resp_status(response) %in% c(200, 409)
    })
}

actions_cache_ask <- function(...) {
  httr2::resp_body_json(httr2::req_perform(actions_cache_request(...)))
}

# Also finds keys with something added, see actions_cache_put()
actions_cache_lookup <- function(key) {
  actions_cache_request(
    "GetCacheEntryDownloadURL",
    key,
    restore_keys = list(paste0("tarchive-", key))
  )
}

# A finished upload can take a moment to show.
actions_cache_find <- function(key, seconds) {
  last <- Sys.time() + seconds
  repeat {
    entry <- httr2::resp_body_json(httr2::req_perform(actions_cache_lookup(
      key
    )))
    if (isTRUE(entry$ok) || Sys.time() >= last) {
      return(entry)
    }
    Sys.sleep(0.1)
  }
}

actions_cache_has <- function(layer, keys) {
  results <- perform(lapply(keys, actions_cache_lookup), at_once = 20)
  failed <- Filter(\(x) inherits(x, "error"), results)
  if (length(failed) > 0) {
    stop(failed[[1]])
  }
  vapply(results, \(x) isTRUE(httr2::resp_body_json(x)$ok), NA)
}

actions_cache_get <- function(layer, key, file) {
  entry <- actions_cache_find(key, seconds = 3)
  isTRUE(entry$ok) && download(entry$signed_download_url, file)
}

actions_cache_put <- function(layer, key, file) {
  entry <- actions_cache_ask("CreateCacheEntry", key)
  if (!isTRUE(entry$ok)) {
    # Another process has stored it, or has started to and may have died.
    if (isTRUE(actions_cache_find(key, seconds = 5)$ok)) {
      return(invisible())
    }
    key <- paste0(key, "-", basename(tempfile("")))
    entry <- actions_cache_ask("CreateCacheEntry", key)
  }
  put <- \(body, ...) {
    http_request(entry$signed_upload_url) |>
      httr2::req_url_query(...) |>
      httr2::req_method("PUT") |>
      httr2::req_body_raw(body, "application/octet-stream") |>
      httr2::req_error(body = \(response) {
        httr2::resp_header(response, "x-ms-error-code")
      })
  }
  size <- file.size(file)
  part_size <- 8e6
  if (size <= part_size) {
    put(readBin(file, "raw", size)) |>
      httr2::req_headers("x-ms-blob-type" = "BlockBlob") |>
      httr2::req_perform()
  } else {
    name <- \(i) jsonlite::base64_enc(charToRaw(sprintf("%06d", i)))
    put_parts(file, part_size, \(i, bytes) {
      put(bytes, comp = "block", blockid = name(i))
    })
    names <- vapply(seq_len(ceiling(size / part_size)), name, "")
    list <- paste0("<Latest>", names, "</Latest>", collapse = "")
    paste0("<BlockList>", list, "</BlockList>") |>
      put(comp = "blocklist") |>
      httr2::req_perform()
  }
  done <- actions_cache_ask(
    "FinalizeCacheEntryUpload",
    key,
    size_bytes = whole(size)
  )
  if (!isTRUE(done$ok)) {
    stop("The cache did not accept the upload.")
  }
  if (!isTRUE(actions_cache_find(key, seconds = 60)$ok)) {
    stop("The upload does not show in the cache.")
  }
}

actions_cache_list <- function(layer) {
  cli::cli_abort(c(
    "{.pkg tarchive} does not delete from the GitHub Actions cache.",
    i = "GitHub does that by itself after 7 days without use. {.code gh cache delete} deletes earlier."
  ))
}
