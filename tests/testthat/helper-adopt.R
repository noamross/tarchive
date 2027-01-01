# `targets` as run without this package, then with `repository` in its place
old_pipeline <- function(targets) {
  rlang::inject(pipeline("local", !!targets))
  make()
}
change_to <- function(targets, repository = near_only) {
  rlang::inject(pipeline(!!repository, !!targets))
}
near_only <- quote(tarchive::tar_cas_layered(tarchive::cas_local("layer")))
two_targets <- quote(list(tar_target(one, 1), tar_target(two, one + 1)))

adopt <- function(...) suppressMessages(cas_adopt(...))
bytes <- function(folder = ".") {
  files <- list.files(folder, recursive = TRUE, all.files = TRUE)
  tools::md5sum(file.path(folder, files))
}
meta_lines <- \() readLines("_targets/meta/meta")
reasons <- \(result) rlang::set_names(result$reason, result$name)

other_format <- if (rlang::is_installed("qs2")) {
  "qs"
} else if (rlang::is_installed("nanoparquet")) {
  "parquet"
}
every_kind <- rlang::expr(list(
  tar_target(input, "data.csv", format = "file", repository = "local"),
  tar_target(data, read.csv(input)),
  tar_target(frame, data, format = !!(other_format %||% "rds")),
  tar_target(x, data$a),
  tar_target(part, x * 2, pattern = map(x)),
  tar_target(
    report,
    {
      writeLines(paste(sum(part)), "report.txt")
      "report.txt"
    },
    format = "file"
  ),
  tar_target(total, sum(part) + nrow(frame))
))
csv <- \(a) write.csv(data.frame(a = a), "data.csv", row.names = FALSE)

# All messages as one line, so that the width of the console does not matter
said <- function(code) {
  messages <- testthat::capture_messages(code)
  gsub("\\s+", " ", paste(messages, collapse = " "))
}
# A first layer that is not a folder
bucket <- function(s3, ...) {
  rlang::expr(tarchive::tar_cas_layered(
    tarchive::cas_s3("store", endpoint = !!s3$endpoint),
    !!!rlang::exprs(...)
  ))
}
change_lines <- function(change) {
  writeLines(change(meta_lines()), "_targets/meta/meta")
}
changed_rows <- \(before) which(meta_lines() != before)
