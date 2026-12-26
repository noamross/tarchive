# A layer is a list with a `type` and the arguments of the function that made it.
new_layer <- function(type, ...) {
  c(list(type = type), Filter(Negate(is.null), list(...)))
}

# The limits of a layer, NULL if it has none
new_limits <- function(max_size, max_days, max_n, call = rlang::caller_env()) {
  limits <- list(max_size = max_size, max_days = max_days, max_n = max_n)
  limits <- Filter(Negate(is.null), limits)
  for (name in names(limits)) {
    x <- limits[[name]]
    if (!rlang::is_bare_numeric(x, 1) || is.na(x) || x < 0) {
      cli::cli_abort("{.arg {name}} must be a number, 0 or more.", call = call)
    }
  }
  if (length(limits) > 0) limits
}

is_layer <- function(x) is.list(x) && is.character(x$type)

# Returns the layers without their limits. These must not get into the text that targets saves,
# because every change of it builds all targets again.
check_layers <- function(layers, call = rlang::caller_env()) {
  if (is_layer(layers)) {
    layers <- list(layers)
  }
  if (!is.list(layers) || !all(vapply(layers, is_layer, NA))) {
    cli::cli_abort(
      "Layers come from {.fn cas_local}, {.fn cas_s3}, {.fn cas_actions_cache} and {.fn cas_release}.",
      call = call
    )
  }
  lapply(layers, \(layer) layer[names(layer) != "limits"])
}

# For one layer, with or without limits, or a list of layers
layer_id <- function(layer) {
  layer$limits <- NULL
  secretbase::siphash13(paste(deparse(layer), collapse = ""))
}

# The layer where results wait: a folder that comes first. NULL if there is none.
near_layer <- function(layers) {
  if (layers[[1]]$type == "local") layers[[1]]
}

far_layers <- function(layers) {
  if (is.null(near_layer(layers))) layers else layers[-1]
}

offline <- function() {
  tolower(Sys.getenv("TARCHIVE_OFFLINE")) %in% c("true", "1", "yes")
}

# Can this process read from a far layer, or write to it?
usable <- function(layer, what = c("read", "write")) {
  what <- match.arg(what)
  !offline() && layer_access(layer)[[what]]
}

why_not <- function(layer) {
  if (offline()) "TARCHIVE_OFFLINE is set" else layer_access(layer)$why
}

# A call by the user looks again: credentials can be corrected by now, a release can be gone.
look_again <- function() {
  the$access <- list()
  the$clients <- list()
  the$buckets <- character()
  the$releases <- list()
  the$files <- list()
  if (rlang::is_installed("paws.common")) {
    paws.common::paws_reset_cache()
  }
}

# list(read, write, why): asked once, and said once if something is missing
layer_access <- function(layer) {
  id <- layer_id(layer)
  if (is.null(the$access[[id]])) {
    access <- switch(
      layer$type,
      local = local_access(layer),
      s3 = s3_access(layer),
      actions_cache = actions_cache_access(layer),
      release = release_access(layer)
    )
    the$access[[id]] <- access
    if (!is.null(access$why)) {
      cli::cli_inform(c(
        i = if (access$read) {
          "{layer_label(layer)} can only be read: {access$why}."
        } else {
          "Going on without {layer_label(layer)}: {access$why}."
        }
      ))
    }
  }
  the$access[[id]]
}

layer_label <- function(layer) {
  switch(
    layer$type,
    local = paste("the folder", layer$path %||% "cas in the targets store"),
    s3 = paste0("s3://", paste(c(layer$bucket, layer$prefix), collapse = "/")),
    actions_cache = "the GitHub Actions cache",
    release = paste0("the release ", layer$tag, " of ", layer$repo)
  )
}

# Which keys are there? Stops if the layer does not answer.
layer_has <- function(layer, keys) {
  switch(
    layer$type,
    local = local_has(layer, keys),
    s3 = s3_has(layer, keys),
    actions_cache = actions_cache_has(layer, keys),
    release = release_has(layer, keys)
  )
}

# Store one file. Stops if that fails.
layer_put <- function(layer, key, file) {
  switch(
    layer$type,
    local = local_put(layer, key, file),
    s3 = s3_put(layer, key, file),
    actions_cache = actions_cache_put(layer, key, file),
    release = release_put(layer, key, file)
  )
}

# Fetch one file. Returns FALSE if it is not there, and stops if the layer does not answer.
layer_get <- function(layer, key, file) {
  switch(
    layer$type,
    local = local_get(layer, key, file),
    s3 = s3_get(layer, key, file),
    actions_cache = actions_cache_get(layer, key, file),
    release = release_get(layer, key, file)
  )
}

# A data frame with key, size and time
layer_list <- function(layer) {
  switch(
    layer$type,
    local = local_list(layer),
    s3 = s3_list(layer),
    actions_cache = actions_cache_list(layer),
    release = release_list(layer)
  )
}

layer_delete <- function(layer, keys) {
  switch(
    layer$type,
    local = local_delete(layer, keys),
    s3 = s3_delete(layer, keys),
    release = release_delete(layer, keys)
  )
}
