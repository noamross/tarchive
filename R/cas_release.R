#' Layer: the files of a GitHub release
#'
#' For results that everybody who can read a GitHub repository should be able
#' to use, without another service. All requests go through the package \pkg{gh},
#' which you have to install.
#'
#' Reading from a public repository needs no token. To store results, \pkg{gh}
#' needs a token that may write to the repository. It looks for it in the
#' environment variables `GITHUB_PAT` and `GITHUB_TOKEN` and among the
#' credentials of git. In GitHub Actions, the job needs
#' `permissions: contents: write`, and the step
#' `env: GITHUB_PAT: ${{ secrets.GITHUB_TOKEN }}`.
#'
#' The first upload makes the release, marked as a pre-release. Limits of
#' GitHub: 1,000 files per release, less than 2 GiB per file, and about 500
#' uploads per hour. So this layer suits pipelines with few or large results.
#' With `max_n = 900` old results make room for new ones.
#'
#' @param repo The repository, as `"owner/name"`.
#' @param tag The tag of the release.
#' @inheritParams cas_local
#' @returns A layer for [tar_cas_layered()].
#' @export
#' @examplesIf rlang::is_installed("gh")
#' cas_release("owner/name")
cas_release <- function(
  repo,
  tag = "targets-cas",
  max_size = NULL,
  max_days = NULL,
  max_n = NULL
) {
  check_string(repo)
  check_string(tag)
  if (!grepl("^[^/]+/[^/]+$", repo)) {
    cli::cli_abort("{.arg repo} must look like {.val owner/name}.")
  }
  rlang::check_installed("gh", "to use `cas_release()`.")
  new_layer(
    "release",
    repo = repo,
    tag = tag,
    limits = new_limits(max_size, max_days, max_n)
  )
}

github <- function(endpoint, ..., seconds = 60) {
  old <- options(gh_cache = FALSE) # {gh} would repeat answers for a minute
  on.exit(options(old))
  # Uploads go to another address, for which {gh} would not find the token.
  token <- gh::gh_token()
  try_again(seconds = seconds, \() {
    gh::gh(endpoint, ..., .token = token, .progress = FALSE)
  })
}

release_path <- function(layer, ...) {
  paste0("/repos/", layer$repo, "/releases", ...)
}

release_access <- function(layer) {
  visible <- tryCatch(
    {
      github(paste0("/repos/", layer$repo))
      TRUE
    },
    http_error_404 = \(e) FALSE
  )
  token <- nzchar(gh::gh_token())
  list(
    read = visible,
    write = visible && token,
    why = if (!visible) {
      "there is no such repository, or no token that may see it"
    } else if (!token) {
      "there is no GitHub token"
    }
  )
}

# NULL if there is none yet
release_find <- function(layer) {
  tryCatch(
    github(release_path(layer, "/tags/", layer$tag)),
    http_error_404 = \(e) NULL
  )
}

release_make <- function(layer) {
  tryCatch(
    github(
      paste("POST", release_path(layer)),
      tag_name = layer$tag,
      name = layer$tag,
      body = "Results of R pipelines, stored under their hash by the package {tarchive}.",
      prerelease = TRUE,
      make_latest = "false"
    ),
    # Another process was faster.
    http_error_422 = \(e) release_find(layer) %||% stop(e)
  )
}

# All files of the release. `complete` is FALSE for uploads that were cut off.
release_files <- function(layer) {
  release <- release_find(layer)
  files <- if (!is.null(release)) {
    github(release_path(layer, "/", whole(release$id), "/assets"), .limit = Inf)
  }
  field <- \(name, type) vapply(files, \(x) x[[name]], type)
  files <- data.frame(
    key = field("name", ""),
    id = whole(field("id", 0)),
    size = field("size", 0),
    time = as.POSIXct(field("created_at", ""), "UTC", "%Y-%m-%dT%H:%M:%SZ"),
    complete = field("state", "") == "uploaded"
  )
  the$files[[layer_id(layer)]] <- files
  files
}

whole <- function(x) format(x, scientific = FALSE, trim = TRUE)

release_has <- function(layer, keys) {
  files <- release_files(layer)
  keys %in% files$key[files$complete]
}

release_get <- function(layer, key, file) {
  # The public address needs no list of files, and does not count towards the limits of the API.
  site <- Sys.getenv("GITHUB_SERVER_URL", "https://github.com")
  address <- paste(
    c(site, layer$repo, "releases/download", layer$tag, key),
    collapse = "/"
  )
  if (download(address, file)) {
    return(TRUE)
  }
  find <- \(files) files$id[files$key == key & files$complete]
  id <- find(the$files[[layer_id(layer)]])
  if (length(id) == 0) {
    id <- find(release_files(layer))
  }
  if (length(id) == 0) {
    return(FALSE)
  }
  github(
    release_path(layer, "/assets/", id),
    .accept = "application/octet-stream",
    .destfile = file,
    .overwrite = TRUE,
    seconds = Inf # {curl} ends a download that stands still.
  )
  TRUE
}

release_put <- function(layer, key, file, again = TRUE) {
  name <- layer_id(layer)
  if (is.null(the$releases[[name]])) {
    the$releases[[name]] <- release_find(layer) %||% release_make(layer)
  }
  address <- sub("[{].*", "", the$releases[[name]]$upload_url)
  tryCatch(
    github(
      paste0("POST ", address, "?name=", key),
      readBin(file, "raw", file.size(file)),
      .send_headers = c("Content-Type" = "application/octet-stream"),
      seconds = upload_limit(file)
    ),
    http_error_422 = \(e) {
      # The name is taken: by the same content, or by an upload that was cut off.
      files <- release_files(layer)
      taken <- files[files$key == key, ]
      if (nrow(taken) == 0 || !(taken$complete || again)) {
        stop(e)
      }
      if (!taken$complete) {
        release_delete(layer, key)
        release_put(layer, key, file, again = FALSE)
      }
    }
  )
}

release_list <- function(layer) release_files(layer)[c("key", "size", "time")]

release_delete <- function(layer, keys) {
  files <- the$files[[layer_id(layer)]]
  for (id in files$id[files$key %in% keys]) {
    tryCatch(
      github(paste("DELETE", release_path(layer, "/assets/", id))),
      http_error_404 = \(e) NULL # it is gone already
    )
  }
}
