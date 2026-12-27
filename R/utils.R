`%||%` <- function(x, y) if (is.null(x)) y else x

check_string <- function(
  x,
  null = FALSE,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (null && is.null(x)) {
    return(invisible())
  }
  if (!rlang::is_string(x) || !nzchar(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a string{if (null) ' or NULL'}.",
      call = call
    )
  }
}

# Keys become file names and parts of addresses.
is_key <- function(x) {
  is.character(x) & grepl("^[A-Za-z0-9][A-Za-z0-9._-]*$", x)
}

check_key <- function(key, call = rlang::caller_env()) {
  if (length(key) != 1 || !is_key(key)) {
    cli::cli_abort(
      "A key consists of letters, digits, dots, hyphens and underscores.",
      call = call
    )
  }
}

# Also for a folder that does not exist yet
absolute_path <- function(path) {
  path <- path.expand(path)
  if (grepl("^([/\\\\]|[A-Za-z]:)", path)) path else file.path(getwd(), path)
}

clock <- function() proc.time()[["elapsed"]]

is_inside <- function(path, folder) {
  startsWith(
    normalizePath(path, "/", mustWork = FALSE),
    paste0(normalizePath(folder, "/", mustWork = FALSE), "/")
  )
}

format_size <- function(bytes) {
  format(
    structure(bytes, class = "object_size"),
    units = "auto",
    standard = "SI"
  )
}

# Text from elsewhere as bullets of a cli message
bullets <- function(text, bullet = "x") {
  rlang::set_names(gsub("([{}])", "\\1\\1", text), rep(bullet, length(text)))
}

# The hashes that targets gives to results
is_hash <- function(x) grepl("^[0-9a-f]{16}$", x)
