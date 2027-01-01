test_that("nothing is built again after a pipeline was taken over", {
  skip_if(is.null(other_format))
  local_project()
  csv(1:3)
  old_pipeline(every_kind)
  names <- c("data", "frame", "x", "part", "report", "total")
  read <- \() lapply(rlang::set_names(names), targets::tar_read_raw)
  before <- read()
  change_to(every_kind)

  result <- adopt(dry_run = FALSE)
  expect_named(result, c("name", "key", "size", "adopted", "reason"))
  expect_equal(sum(result$adopted), 8) # 5 stems and 3 branches
  expect_equal(result$name[!result$adopted], "input")
  make()
  expect_equal(unique(progress()), "skipped")
  expect_equal(read(), before)

  unlink("_targets/objects", recursive = TRUE)
  make()
  expect_equal(unique(progress()), "skipped")
  expect_equal(read(), before)

  csv(c(1, 2, 4))
  make()
  built <- targets::tar_progress()
  built <- built$name[built$progress == "completed"]
  expect_true(all(c("input", "data", "total") %in% built))
  expect_equal(sum(startsWith(built, "part_")), 1)
  expect_equal(targets::tar_read(total), 17)
})

test_that("another copy with the code, the metadata and the layer builds nothing", {
  local_project()
  csv(1:3)
  old_pipeline(every_kind)
  change_to(every_kind)
  adopt(dry_run = FALSE)
  first <- getwd()
  local_project()
  file.copy(file.path(first, c("_targets.R", "data.csv")), ".")
  file.copy(file.path(first, "layer"), ".", recursive = TRUE)
  dir.create("_targets/meta", recursive = TRUE)
  file.copy(file.path(first, "_targets/meta/meta"), "_targets/meta")
  expect_equal(targets::tar_read(total), 15)
  expect_equal(readLines(targets::tar_read(report)), "12")
  make()
  expect_equal(unique(progress()), "skipped")
})

test_that("a dry run changes nothing", {
  local_project()
  old_pipeline(two_targets)
  change_to(two_targets)
  before <- bytes()
  expect_message(result <- cas_adopt(), "Would take over 2 results")
  expect_equal(result$adopted, c(TRUE, TRUE))
  expect_equal(bytes(), before)
})

test_that("only the repository of the results taken over changes in the metadata", {
  local_project()
  csv(1:3)
  old_pipeline(every_kind)
  change_to(every_kind)
  before <- meta_lines()
  old <- bytes("_targets/meta")[["_targets/meta/meta"]]
  expect_message(cas_adopt(dry_run = FALSE), "unlink")
  after <- meta_lines()
  expect_equal(length(after), length(before))
  changed <- which(after != before)
  name <- sub("[|].*", "", before[changed])
  expect_setequal(
    sub("_[0-9a-f]{16}$", "", name),
    c("data", "frame", "x", "part", "report", "total")
  )
  expect_length(changed, 9) # 5 stems, 3 branches and their pattern
  columns <- strsplit(before[[1]], "|", fixed = TRUE)[[1]]
  at <- match("repository", columns)
  text <- targets::tar_manifest(fields = "repository", names = "total")
  for (i in changed) {
    x <- strsplit(before[[i]], "|", fixed = TRUE)[[1]]
    y <- strsplit(after[[i]], "|", fixed = TRUE)[[1]]
    expect_equal(y[[at]], text$repository)
    expect_equal(y[-at], x[-at])
  }
  copy <- list.files(
    "_targets/meta",
    "^meta-before-cas_adopt-",
    full.names = TRUE
  )
  expect_length(copy, 1)
  expect_equal(unname(tools::md5sum(copy)), unname(old))
})

test_that("what cannot be taken over is left out with the reason", {
  local_project()
  old_pipeline(quote(list(
    tar_target(fine, 1),
    tar_target(deleted, 2),
    tar_target(changed, 3),
    tar_target(failed, stop("no"), error = "null"),
    tar_target(removed, 4),
    tar_target(
      both,
      {
        writeLines("a", "a.txt")
        writeLines("b", "b.txt")
        c("a.txt", "b.txt")
      },
      format = "file"
    ),
    tar_target(
      folder,
      {
        dir.create("out", showWarnings = FALSE)
        writeLines("a", "out/a.txt")
        "out"
      },
      format = "file"
    )
  )))
  unlink("_targets/objects/deleted")
  saveRDS(30, "_targets/objects/changed")
  change_to(quote(list(
    tar_target(fine, 1),
    tar_target(deleted, 2),
    tar_target(changed, 3),
    tar_target(failed, stop("no"), error = "null"),
    tar_target(
      both,
      {
        writeLines("a", "a.txt")
        writeLines("b", "b.txt")
        c("a.txt", "b.txt")
      },
      format = "file"
    ),
    tar_target(
      folder,
      {
        dir.create("out", showWarnings = FALSE)
        writeLines("a", "out/a.txt")
        "out"
      },
      format = "file"
    )
  )))
  expect_message(result <- cas_adopt(dry_run = FALSE), "Left out 6 results")
  expect_equal(
    reasons(result)[sort(result$name)],
    c(
      both = "a folder or several files",
      changed = "the file has changed",
      deleted = "there is no file",
      failed = "failed or never finished",
      fine = NA,
      folder = "a folder or several files",
      removed = "not in the pipeline any more"
    )
  )
  expect_equal(result$adopted, result$name == "fine")
  expect_equal(stored("layer"), result$key[result$adopted])
  meta <- targets::tar_meta(fields = "repository", targets_only = TRUE)
  expect_equal(meta$name[meta$repository != "local"], "fine")
})

test_that("later layers get the results with cas_push()", {
  local_project()
  old_pipeline(two_targets)
  change_to(
    two_targets,
    quote(tarchive::tar_cas_layered(
      tarchive::cas_local("layer"),
      tarchive::cas_local("far"),
      upload = "manual"
    ))
  )
  expect_message(cas_adopt(dry_run = FALSE), "cas_push")
  expect_equal(stored("far"), character())
  expect_equal(sort(waiting()), keys_of())
  suppressMessages(cas_push())
  expect_equal(stored("far"), keys_of())
  expect_equal(waiting(), character())
})

test_that("without a folder first, results are sent at once, and that is said", {
  s3 <- local_s3()
  local_project()
  old_pipeline(two_targets)
  change_to(
    two_targets,
    rlang::expr(tarchive::tar_cas_layered(
      tarchive::cas_s3("store", endpoint = !!s3$endpoint)
    ))
  )
  expect_message(cas_adopt(), "sent inside")
  expect_equal(list.files(s3$folder), character())
  suppressMessages(expect_message(
    cas_adopt(dry_run = FALSE),
    "Sending 2 results"
  ))
  expect_setequal(list.files(s3$folder), keys_of())
  make()
  expect_equal(unique(progress()), "skipped")
})

test_that("it stops before it changes anything", {
  local_project()
  change_to(two_targets)
  expect_error(cas_adopt(), "no metadata")
  old_pipeline(two_targets)
  expect_error(cas_adopt(dry_run = FALSE), "tar_cas_layered")
  change_to(two_targets)
  lines <- meta_lines()
  lines[[1]] <- sub("repository", "elsewhere", lines[[1]])
  writeLines(lines, "_targets/meta/meta")
  before <- bytes()
  expect_error(cas_adopt(dry_run = FALSE), "repository")
  expect_equal(bytes(), before)
})

test_that("a second call changes nothing", {
  local_project()
  old_pipeline(two_targets)
  change_to(two_targets)
  adopt(dry_run = FALSE)
  before <- bytes()
  expect_message(result <- cas_adopt(dry_run = FALSE), "nothing to take over")
  expect_false(any(result$adopted))
  expect_equal(bytes(), before)
})

test_that("it stops while the pipeline seems to run", {
  local_project()
  old_pipeline(two_targets)
  change_to(two_targets)
  other <- callr::r_bg(\() Sys.sleep(60))
  withr::defer(other$kill())
  process <- \(created) {
    writeLines(
      c(
        "name|value",
        paste0("pid|", other$get_pid()),
        paste0("created|", created)
      ),
      "_targets/meta/process"
    )
  }
  time <- ps::ps_create_time(ps::ps_handle(other$get_pid()))
  process(format(time, "%Y-%m-%d %H:%M:%OS6", tz = "UTC"))
  before <- bytes()
  expect_error(cas_adopt(dry_run = FALSE), "running")
  expect_equal(bytes(), before)
  # Another process has the number of one that has ended.
  process("2000-01-01 00:00:00.000000")
  expect_equal(sum(adopt()$adopted), 2)
})
