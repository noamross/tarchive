# Imitations of two services of GitHub, for one test each. They run in a process of their own.
local_service <- function(app, ..., env = parent.frame()) {
  port <- httpuv::randomPort()
  url <- paste0("http://127.0.0.1:", port)
  process <- callr::r_bg(
    \(app, url, port, ...) {
      httpuv::runServer("127.0.0.1", port, list(call = app(url, ...)))
    },
    list(app, url, port, ...),
    supervise = TRUE
  )
  withr::defer(process$kill(), envir = env)
  for (i in 1:100) {
    up <- try(curl::curl_fetch_memory(paste0(url, "/up")), silent = TRUE)
    if (!inherits(up, "try-error")) {
      break
    }
    Sys.sleep(0.05)
  }
  url
}

local_actions_cache <- function(env = parent.frame()) {
  skip_if_not_installed("callr")
  skip_if_not_installed("httpuv")
  url <- local_service(imitated_cache, env = env)
  withr::local_envvar(
    GITHUB_ACTIONS = "true",
    ACTIONS_RESULTS_URL = url,
    ACTIONS_RUNTIME_TOKEN = "a-token",
    .local_envir = env
  )
  forget()
  url
}

# The cache of GitHub Actions and its storage. Like the real one it does not show a finished
# upload at once: the first lookup fails.
imitated_cache <- function(url) {
  entries <- new.env()
  blobs <- new.env()
  answer <- \(x, status = 200L, headers = list()) {
    body <- if (is.raw(x)) x else jsonlite::toJSON(x, auto_unbox = TRUE)
    type <- list("Content-Type" = "application/json")
    list(status = status, headers = c(type, headers), body = body)
  }
  store <- function(request, id, body) {
    query <- httr2::url_query_parse(sub("^[?]", "", request$QUERY_STRING))
    if (identical(query$comp, "block")) {
      blobs[[paste(id, query$blockid)]] <- body
    } else if (identical(query$comp, "blocklist")) {
      found <- gregexpr("(?<=<Latest>)[^<]+", rawToChar(body), perl = TRUE)
      parts <- paste(id, regmatches(rawToChar(body), found)[[1]])
      blobs[[id]] <- do.call(c, unname(mget(parts, blobs)))
    } else if (identical(request$HTTP_X_MS_BLOB_TYPE, "BlockBlob")) {
      blobs[[id]] <- body
    } else {
      return(answer(list(), 400L))
    }
    answer(list(), 201L)
  }
  function(request) {
    body <- request$rook.input$read()
    path <- request$PATH_INFO
    if (startsWith(path, "/blob/")) {
      id <- basename(path)
      if (request$REQUEST_METHOD == "PUT") {
        return(store(request, id, body))
      }
      return(
        if (is.null(blobs[[id]])) answer(list(), 404L) else answer(blobs[[id]])
      )
    }
    if (!identical(request$HTTP_AUTHORIZATION, "Bearer a-token")) {
      return(answer(list(msg = "bad token"), 401L))
    }
    asked <- jsonlite::fromJSON(rawToChar(body))
    id <- paste(asked$key, asked$version, sep = ".")
    address <- \(id) paste0(url, "/blob/", id)
    switch(
      basename(path),
      CreateCacheEntry = {
        if (!is.null(entries[[id]])) {
          return(answer(list(code = "already_exists"), 409L))
        }
        entries[[id]] <- "started"
        answer(list(ok = TRUE, signed_upload_url = address(id)))
      },
      FinalizeCacheEntryUpload = {
        ok <- as.numeric(asked$size_bytes) == length(blobs[[id]])
        if (ok) {
          entries[[id]] <- "finished"
        }
        answer(list(ok = ok))
      },
      GetCacheEntryDownloadURL = {
        starts <- c(paste0(asked$key, "."), asked$restore_keys)
        ids <- Filter(\(id) any(startsWith(id, starts)), ls(entries))
        states <- vapply(ids, \(id) entries[[id]], "")
        for (id in ids[states == "finished"]) {
          entries[[id]] <- "visible"
        }
        found <- ids[states == "visible"]
        answer(list(
          ok = length(found) > 0,
          signed_download_url = if (length(found) > 0) address(found[[1]])
        ))
      }
    )
  }
}

local_github <- function(private = FALSE, env = parent.frame()) {
  skip_if_not_installed("gh")
  skip_if_not_installed("callr")
  skip_if_not_installed("httpuv")
  url <- local_service(imitated_github, private, env = env)
  # {gh} looks for a token under a name that depends on the address.
  name <- paste0("GITHUB_PAT_AT_", gsub("[.:]", "_", basename(url)))
  token <- rlang::set_names("ghp_0123456789abcdefghijklmnopqrstuvwxyz", name)
  withr::local_envvar(token, .local_envir = env)
  withr::local_envvar(
    GITHUB_API_URL = url,
    GITHUB_SERVER_URL = url,
    .local_envir = env
  )
  forget()
  list(
    url = url,
    log = \() {
      httr2::resp_body_json(
        httr2::req_perform(httr2::request(paste0(url, "/log"))),
        simplifyVector = TRUE
      )
    }
  )
}

# The part of GitHub's interface for releases that the package uses, for the repository me/project
imitated_github <- function(url, private) {
  release <- NULL
  files <- list()
  log <- character()
  next_id <- 2147483700 # larger than an integer in R, as at GitHub
  answer <- \(x, status = 200L, headers = list()) {
    body <- if (is.raw(x)) x else jsonlite::toJSON(x, auto_unbox = TRUE)
    type <- if (is.raw(x)) "application/octet-stream" else "application/json"
    list(
      status = status,
      headers = c(list("Content-Type" = type), headers),
      body = body
    )
  }
  missing <- \() answer(list(message = "Not Found"), 404L)
  describe <- \(file) file[c("name", "id", "size", "state", "created_at")]
  function(request) {
    body <- request$rook.input$read()
    path <- sub("^/api/v3", "", request$PATH_INFO) # {gh} adds it for other addresses
    query <- httr2::url_query_parse(sub("^[?]", "", request$QUERY_STRING))
    if (path == "/log") {
      return(answer(log))
    }
    asked <- paste(request$REQUEST_METHOD, path)
    if (path != "/up") {
      log <<- c(log, asked)
    }
    allowed <- !is.null(request$HTTP_AUTHORIZATION)
    at <- \(name) which(vapply(files, \(x) x$name == name, NA))
    if (startsWith(path, "/me/project/releases/download/")) {
      i <- at(basename(path))
      if (private || length(i) == 0) {
        return(missing())
      }
      return(answer(files[[i]]$content))
    }
    if (private && !allowed) {
      return(missing())
    }
    if (request$REQUEST_METHOD != "GET" && !allowed) {
      return(answer(list(message = "Requires authentication"), 401L))
    }
    if (asked == "GET /repos/me/project") {
      return(answer(list(private = private)))
    }
    if (startsWith(asked, "GET /repos/me/project/releases/tags/")) {
      if (is.null(release) || release$tag_name != basename(path)) {
        return(missing())
      }
      return(answer(release))
    }
    if (asked == "POST /repos/me/project/releases") {
      if (!is.null(release)) {
        return(answer(list(message = "Validation Failed"), 422L))
      }
      release <<- c(
        jsonlite::fromJSON(rawToChar(body)),
        id = next_id,
        # GitHub takes uploads at another address.
        upload_url = paste0(
          sub("127.0.0.1", "localhost", url, fixed = TRUE),
          "/uploads{?name,label}"
        )
      )
      return(answer(release, 201L))
    }
    if (asked == "POST /uploads") {
      if (length(at(query$name)) > 0) {
        return(answer(
          list(
            message = "Validation Failed",
            errors = list(list(code = "already_exists"))
          ),
          422L
        ))
      }
      next_id <<- next_id + 1
      # A file with the content "cut off" stays in the state of an upload that broke
      cut <- identical(rawToChar(utils::head(body, 7)), "cut off")
      file <- list(
        name = query$name,
        id = next_id,
        size = length(body),
        state = if (cut) "starter" else "uploaded",
        created_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        content = body
      )
      files <<- c(files, list(file))
      return(answer(describe(file), 201L))
    }
    if (
      asked ==
        paste0(
          "GET /repos/me/project/releases/",
          format(release$id, scientific = FALSE),
          "/assets"
        )
    ) {
      page <- as.integer(if (is.null(query$page)) 1 else query$page)
      size <- as.integer(query$per_page)
      shown <- files[
        seq_along(files) > (page - 1) * size & seq_along(files) <= page * size
      ]
      more <- if (length(files) > page * size) {
        list(
          Link = paste0(
            "<",
            url,
            path,
            "?per_page=",
            size,
            "&page=",
            page + 1,
            ">; rel=\"next\""
          )
        )
      }
      return(answer(lapply(shown, describe), headers = as.list(more)))
    }
    i <- which(vapply(
      files,
      \(x) format(x$id, scientific = FALSE) == basename(path),
      NA
    ))
    if (length(i) == 0) {
      return(missing())
    }
    if (request$REQUEST_METHOD == "DELETE") {
      files <<- files[-i]
      return(answer(list()))
    }
    answer(files[[i]]$content)
  }
}
