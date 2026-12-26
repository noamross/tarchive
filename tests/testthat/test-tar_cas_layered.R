test_that("definitions are checked", {
  expect_error(tar_cas_layered(), "at least one")
  expect_error(tar_cas_layered("here"), "cas_local")
  expect_error(
    tar_cas_layered(cas_local(), cas_local("far"), upload = "soon"),
    "after"
  )
  expect_error(tar_cas_layered(cas_s3("a"), upload = "after"), "cas_local")
  expect_error(cas_local(1), "path")
})

test_that("another machine with the same metadata builds nothing", {
  local_project()
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local(),
      tarchive::cas_local("far")
    ),
    {
      list(
        tar_target(one, 1),
        tar_target(
          file,
          {
            writeLines("text", "out.txt")
            "out.txt"
          },
          format = "file"
        )
      )
    }
  )
  make()
  expect_true(file.exists("out.txt"))
  file.rename("_targets/cas", "gone")
  unlink("out.txt")
  make()
  expect_equal(unique(progress()), "skipped")
  expect_equal(targets::tar_read(one), 1)
  expect_equal(readLines(targets::tar_read(file)), "text")
})

test_that("a change of `upload` rebuilds nothing, and the metadata names no place on this computer", {
  local_project()
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local(),
      tarchive::cas_local("far"),
      upload = "manual"
    ),
    list(tar_target(one, 1))
  )
  make()
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local(),
      tarchive::cas_local("far"),
      upload = "now"
    ),
    list(tar_target(one, 1))
  )
  make()
  expect_equal(progress(), "skipped")
  repository <- targets::tar_meta(one)$repository
  fields <- strsplit(repository, "&", fixed = TRUE)[[1]]
  code <- vapply(
    sub("^[a-z]+=", "", fields[-1]),
    \(x) rawToChar(jsonlite::base64url_dec(x)),
    ""
  )
  expect_match(code[1], "tarchive::cas_upload(key, path, ", fixed = TRUE)
  expect_no_match(paste(code, collapse = " "), basename(getwd()), fixed = TRUE)
  expect_lt(nchar(repository), 700)
})

test_that("a layer can be added later without building again", {
  local_project()
  pipeline(
    tarchive::tar_cas_layered(tarchive::cas_local("near")),
    list(tar_target(x, 1), tar_target(y, x + 1))
  )
  make()
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local("near"),
      tarchive::cas_local("far")
    ),
    list(tar_target(x, 1), tar_target(y, x + 1), tar_target(z, y + 1)),
    cue = tar_cue(repository = FALSE)
  )
  make()
  expect_setequal(progress(c(x, y)), "skipped")
  expect_equal(progress(z), "completed")
  expect_equal(targets::tar_read(z), 3)
  # What was there before stays in the old layers.
  expect_equal(stored("far"), targets::tar_meta(z)$data)
})

test_that("a pipeline goes on after a target failed before it had a result", {
  local_project()
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local(),
      tarchive::cas_local("far")
    ),
    list(tar_target(one, 1), tar_target(two, stop("on purpose")))
  )
  expect_error(make(), "on purpose")
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local(),
      tarchive::cas_local("far")
    ),
    list(tar_target(one, 1), tar_target(two, one + 1))
  )
  make()
  expect_equal(targets::tar_read(two), 2)
  expect_equal(stored("far"), keys_of())
})

test_that("messages about definitions name what is missing", {
  expect_snapshot(tar_cas_layered(), error = TRUE)
  expect_snapshot(tar_cas_layered("here"), error = TRUE)
  expect_snapshot(
    tar_cas_layered(cas_local(), cas_local("far"), upload = "soon"),
    error = TRUE
  )
  expect_snapshot(
    tar_cas_layered(cas_actions_cache(), upload = "after"),
    error = TRUE
  )
})
