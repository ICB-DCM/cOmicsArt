# The session folder www/<token>/ that server.R creates at session start;
# Dataset 1's folder is made on "Add as Dataset"

test_that("the session folder is deleted when the session ends", {
  withr::local_dir(app_dir)
  withr::local_options(shiny.testmode = TRUE)
  session_dir <- NULL
  testServer(shinyAppDir("."), {
    session_dir <<- file.path("www", session$token)
    expect_true(dir.exists(session_dir))
    # Dataset 1's folder, with its own report, once it is added
    expect_false(dir.exists(file.path(session_dir, "dataset_1")))
    session$setInputs(`upload-omic_type_testdata` = "Lipidomics", first_visit = FALSE)
    session$setInputs(`upload-EasyTestForUser` = 1)
    session$setInputs(`selection-add_dataset` = 1)
    expect_true(file.exists(file.path(session_dir, "dataset_1", "Report.md")))
  })
  expect_false(dir.exists(session_dir))
})

test_that("a session start leaves other sessions' folders alone", {
  withr::local_dir(app_dir)
  withr::local_options(shiny.testmode = TRUE)
  other <- file.path(app_dir, "www", "other_session_token")
  dir.create(other, showWarnings = FALSE)
  withr::defer(unlink(other, recursive = TRUE))
  testServer(shinyAppDir("."), {
    expect_true(dir.exists(other))
  })
})

test_that("the app start deletes session folders left for a day, nothing else", {
  www <- withr::local_tempdir()
  folder <- function(name, hours_old){
    path <- file.path(www, name)
    dir.create(path)
    dir.create(file.path(path, "dataset_1"))
    report <- file.path(path, "dataset_1", "Report.md")
    writeLines("x", report)
    Sys.setFileTime(c(report, file.path(path, "dataset_1"), path), Sys.time() - hours_old * 3600)
    path
  }
  old <- folder(strrep("a1", 16), 25)
  fresh <- folder(strrep("b2", 16), 1)
  # a running session writing into an old folder
  written_to <- folder(strrep("c3", 16), 25)
  writeLines("new", file.path(written_to, "dataset_1", "Report.md"))
  not_a_session <- folder("old_but_not_a_token", 25)
  bundled <- file.path(www, "EnsemblObjects.RDS")
  writeLines("x", bundled)
  Sys.setFileTime(bundled, Sys.time() - 48 * 3600)
  delete_abandoned_session_dirs(www)
  expect_false(dir.exists(old))
  expect_true(dir.exists(fresh))
  expect_true(dir.exists(written_to))
  expect_true(dir.exists(not_a_session))
  expect_true(file.exists(bundled))
})
