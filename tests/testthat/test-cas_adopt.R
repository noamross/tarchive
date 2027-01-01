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
  expect_equal(
    unique(result$reason),
    "already in the layers of its target"
  )
  expect_equal(bytes(), before)
})

test_that("a target that failed later is not called stored", {
  local_project()
  old_pipeline(two_targets)
  change_to(two_targets)
  adopt(dry_run = FALSE)
  change_to(quote(list(tar_target(one, 1), tar_target(two, stop("broken")))))
  expect_error(make(), "broken")
  expect_equal(
    reasons(adopt())[c("one", "two")],
    c(
      one = "already in the layers of its target",
      two = "failed or never finished"
    )
  )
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

test_that("a session without UTF-8 keeps every byte of the metadata", {
  local_project()
  text <- strrep("\u00e4\u00f6\u00fc", 200)
  old_pipeline(rlang::expr(list(
    tar_target(one, {
      warning(!!text)
      1
    }),
    tar_target(two, one + 1)
  )))
  change_to(two_targets)
  before <- readBin("_targets/meta/meta", "raw", 1e6)
  result <- callr::r(
    \() suppressMessages(tarchive::cas_adopt(dry_run = FALSE)),
    env = c(callr::rcmd_safe_env(), LC_ALL = "C", TAR_ASK = "false")
  )
  expect_equal(sum(result$adopted), 2)
  after <- readBin("_targets/meta/meta", "raw", 1e6)
  repository <- targets::tar_manifest(fields = "repository")$repository[[1]]
  longer <- nchar(repository) - nchar("local")
  expect_length(after, length(before) + 2 * longer)
  expect_equal(utils::tail(after, 8), utils::tail(before, 8))
})

test_that("a write that stops half-way leaves the metadata as they were", {
  local_project()
  old_pipeline(two_targets)
  change_to(two_targets)
  before <- meta_lines()
  write <- get("write_bytes", asNamespace("tarchive"))
  for (short in c("^[.]meta-", "before-cas_adopt")) {
    local_mocked_bindings(write_bytes = \(x, file) {
      if (grepl(short, basename(file))) {
        x <- utils::head(x, 10)
      }
      write(x, file)
    })
    expect_error(adopt(dry_run = FALSE), "Could not write")
    expect_equal(meta_lines(), before)
    expect_length(list.files("_targets/meta", "^[.]meta-", all.files = TRUE), 0)
  }
})

test_that("the whole folder of objects is only to be deleted if nothing else is in it", {
  local_project()
  targets <- quote(list(
    tar_target(one, 1),
    tar_target(kept, 2, repository = "local")
  ))
  old_pipeline(targets)
  change_to(targets)
  text <- said(cas_adopt(dry_run = FALSE))
  expect_match(text, "must stay.*kept")
  expect_no_match(text, "recursive = TRUE")
})

test_that("later layers that did not get results are named", {
  s3 <- local_s3()
  local_project()
  old_pipeline(two_targets)
  change_to(two_targets, bucket(s3, tarchive::cas_local("gone/far")))
  text <- said(cas_adopt(dry_run = FALSE))
  expect_match(text, "did not get.*gone/far")
  expect_no_match(text, "cas_push")
})

test_that("targets with a file format that are taken over are named", {
  local_project()
  targets <- quote(list(
    tar_target(
      mine,
      {
        writeLines("a", "mine.txt")
        "mine.txt"
      },
      format = "file"
    ),
    tar_target(one, 1)
  ))
  old_pipeline(targets)
  change_to(targets)
  expect_match(said(cas_adopt()), "mine.*repository = \"local\"")
  expect_match(said(cas_adopt(dry_run = FALSE)), "mine.*repository = \"local\"")
})

test_that("it stops if the pipeline runs or the metadata change while it copies", {
  local_project()
  old_pipeline(two_targets)
  change_to(two_targets)
  keep <- get("local_keep", asNamespace("tarchive"))
  before <- meta_lines()
  local_mocked_bindings(local_keep = \(...) {
    write(before[[2]], "_targets/meta/meta", append = TRUE)
    keep(...)
  })
  expect_error(adopt(dry_run = FALSE), "has changed")
  expect_equal(meta_lines(), c(before, before[[2]], before[[2]]))

  writeLines(before, "_targets/meta/meta")
  other <- callr::r_bg(\() Sys.sleep(60))
  withr::defer(other$kill())
  time <- ps::ps_create_time(ps::ps_handle(other$get_pid()))
  local_mocked_bindings(local_keep = \(...) {
    writeLines(
      c(
        "name|value",
        paste0("pid|", other$get_pid()),
        paste0("created|", format(time, "%Y-%m-%d %H:%M:%OS6", tz = "UTC"))
      ),
      "_targets/meta/process"
    )
    keep(...)
  })
  expect_error(adopt(dry_run = FALSE), "running")
  expect_equal(meta_lines(), before)
})

test_that("after a failure, the metadata are unchanged and only what is missing is sent", {
  s3 <- local_s3()
  local_project()
  old_pipeline(two_targets)
  change_to(two_targets, bucket(s3))
  before <- meta_lines()
  send <- get("send_file", asNamespace("tarchive"))
  n <- 0
  local_mocked_bindings(send_file = \(...) {
    n <<- n + 1
    if (n == 2) "no luck" else send(...)
  })
  expect_error(adopt(dry_run = FALSE), "no luck")
  expect_equal(meta_lines(), before)
  expect_length(list.files(s3$folder), 1)

  local_mocked_bindings(send_file = send)
  expect_match(said(cas_adopt(dry_run = FALSE)), "Sending 1 result ")
  expect_setequal(list.files(s3$folder), keys_of())
})

test_that("the metadata are written only after all results are in the folder", {
  local_project()
  old_pipeline(two_targets)
  change_to(two_targets)
  before <- meta_lines()
  keep <- get("local_keep", asNamespace("tarchive"))
  n <- 0
  local_mocked_bindings(local_keep = \(...) {
    n <<- n + 1
    if (n == 2) stop("no room") else keep(...)
  })
  expect_error(adopt(dry_run = FALSE), "no room")
  expect_equal(meta_lines(), before)
})

test_that("only the last row of a result and of a pattern changes", {
  local_project()
  targets <- quote(list(
    tar_target(x, 1:2),
    tar_target(part, x, pattern = map(x))
  ))
  old_pipeline(targets)
  change_to(targets)
  change_lines(\(lines) {
    c(lines, grep("^(x|part)[|]", lines, value = TRUE))
  })
  before <- meta_lines()
  adopt(dry_run = FALSE)
  last <- \(name) max(grep(paste0("^", name, "[|]"), before))
  branches <- grep("^part_", before)
  expect_setequal(changed_rows(before), c(last("x"), last("part"), branches))
})

test_that("a pattern without a branch that is taken over stays as it is", {
  local_project()
  targets <- quote(list(
    tar_target(x, 1:2),
    tar_target(there, x, pattern = map(x)),
    tar_target(gone, x * 10, pattern = map(x))
  ))
  old_pipeline(targets)
  change_to(targets)
  unlink(list.files("_targets/objects", "^gone_", full.names = TRUE))
  before <- meta_lines()
  adopt(dry_run = FALSE)
  name <- sub("[|].*", "", before[changed_rows(before)])
  expect_true("there" %in% name)
  expect_false(any(startsWith(name, "gone")))
})

test_that("a result with an error is left out, although it has a hash", {
  local_project()
  old_pipeline(two_targets)
  change_to(two_targets)
  # The column of errors is the last one.
  change_lines(\(lines) sub("^(one[|].*)$", "\\1boom", lines))
  result <- adopt()
  expect_equal(
    reasons(result),
    c(one = "failed or never finished", two = NA)
  )
})

test_that("the metadata file is replaced, not written into", {
  local_project()
  old_pipeline(two_targets)
  change_to(two_targets)
  before <- meta_lines()
  expect_true(file.link("_targets/meta/meta", "same-file"))
  adopt(dry_run = FALSE)
  expect_equal(readLines("same-file"), before)
})

test_that("rows that do not look as expected stop it", {
  local_project()
  old_pipeline(two_targets)
  change_to(two_targets)
  lines <- meta_lines()
  # {targets} reads both as before, the text of the rows is not what is looked for.
  for (line in list(
    sub("[|]local[|]", "|\"local\"|", lines),
    sub("^one[|]", "\"one\"|", lines)
  )) {
    writeLines(line, "_targets/meta/meta")
    before <- bytes("_targets/meta")
    expect_error(adopt(dry_run = FALSE), "does not look as expected")
    expect_equal(bytes("_targets/meta"), before)
  }
})
