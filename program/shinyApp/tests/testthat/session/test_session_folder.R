# The session folder www/<token>/ that server.R creates at session start;
# Dataset 1's folder is made on "Add as Dataset"

test_that("the session folder is deleted when the session ends", {
  withr::local_dir(app_dir)
  withr::local_options(shiny.testmode = TRUE)
  session_dir <- NULL
  testServer(shinyAppDir("."), {
    session_dir <<- file.path("www", session$token)
    expect_true(file.exists(file.path(session_dir, "Report.md")))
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
