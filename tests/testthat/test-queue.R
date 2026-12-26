test_that("what could not be sent stays on the list", {
  skip_on_os("windows")
  skip_if(Sys.info()[["effective_user"]] == "root")
  local_project()
  dir.create("far", mode = "0500")
  withr::defer(Sys.chmod("far", "0700"))
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local(),
      tarchive::cas_local("far")
    ),
    {
      list(tar_target(one, 1))
    }
  )
  expect_no_error(make())
  expect_equal(waiting(), keys_of())
  expect_error(suppressMessages(cas_push()), "far")
  Sys.chmod("far", "0700")
  suppressMessages(cas_push())
  expect_equal(stored("far"), keys_of())
})

test_that("results that were made offline are sent by the next run", {
  local_project()
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local(),
      tarchive::cas_local("far")
    ),
    list(tar_target(one, 1), tar_target(two, one + 1))
  )
  withr::with_envvar(c(TARCHIVE_OFFLINE = "true"), {
    make()
    expect_error(cas_push(), "TARCHIVE_OFFLINE")
  })
  expect_equal(stored("far"), character())
  expect_equal(sort(waiting()), keys_of())
  make()
  expect_equal(unique(progress()), "skipped")
  expect_equal(stored("far"), keys_of())
  expect_equal(waiting(), character())
})

test_that("results wait for a layer that cannot be used yet", {
  local_project()
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local(),
      tarchive::cas_local("drive/far")
    ),
    {
      list(tar_target(one, 1))
    }
  )
  make()
  expect_equal(waiting(), keys_of())
  expect_error(suppressMessages(cas_push()), "no folder drive")
  expect_error(suppressMessages(cas_push(all = TRUE)), "no folder drive")
  expect_equal(suppressMessages(cas_status())$stored, c(1, NA))
  dir.create("drive")
  make() # the same session finds the drive, too
  expect_equal(stored("drive/far"), keys_of())
  expect_equal(suppressMessages(cas_status())$stored, c(1, 1))
})

test_that("a failed upload inside a target is made up for at the end of the next run", {
  skip_on_os("windows")
  skip_if(Sys.info()[["effective_user"]] == "root")
  local_project()
  dir.create("far", mode = "0500")
  withr::defer(Sys.chmod("far", "0700"))
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local(),
      tarchive::cas_local("far"),
      upload = "now"
    ),
    list(tar_target(one, 1))
  )
  suppressWarnings(make())
  expect_equal(waiting(), keys_of())
  Sys.chmod("far", "0700")
  make()
  expect_equal(progress(), "skipped")
  expect_equal(stored("far"), keys_of())
})

test_that("results keep waiting if the first folder is not found", {
  local_project()
  pipeline(
    tarchive::tar_cas_layered(
      tarchive::cas_local("near"),
      tarchive::cas_local("far"),
      upload = "manual"
    ),
    list(tar_target(one, 1), tar_target(two, 2))
  )
  make()
  dir.create("subfolder")
  withr::with_dir("subfolder", {
    expect_error(cas_push("../_targets"), "folder near does not have it")
  })
  expect_equal(sort(waiting()), keys_of())
  # What is gone because no target uses it any more is forgotten.
  layers <- list(cas_local("near"), cas_local("far"))
  queue_add("_targets", layers, 2, "0123456789abcdef")
  suppressMessages(cas_push())
  expect_equal(waiting(), character())
  expect_equal(stored("far"), keys_of())
})

test_that("two first folders before the same layer have lists of their own", {
  local_project()
  pipeline(
    "local",
    list(
      tar_target(
        one,
        1,
        repository = tarchive::tar_cas_layered(
          tarchive::cas_local("near1"),
          tarchive::cas_local("far")
        )
      ),
      tar_target(
        two,
        2,
        repository = tarchive::tar_cas_layered(
          tarchive::cas_local("near2"),
          tarchive::cas_local("far")
        )
      )
    )
  )
  make()
  expect_equal(stored("far"), keys_of())
  expect_equal(cas_status()$stored, c(1, 1, 1, 1))
})
