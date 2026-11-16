# Where report lines go: a Dataset's modules write into the Dataset's
# folder www/<token>/<dataset>/; outside a Dataset nothing reports

# A session with its folder www/<token>/ in a temporary app folder, until
# `env` ends
local_session <- function(env = parent.frame()){
  withr::local_dir(withr::local_tempdir(.local_envir = env), .local_envir = env)
  session <- MockShinySession$new()
  dir.create(file.path("www", session$token), recursive = TRUE)
  session
}
read_report <- function(...) readLines(file.path(...))

test_that("a module inside a Dataset reports into the Dataset's folder; outside one it is an error", {
  session <- local_session()
  expect_error(report_dir(session), "not inside a Dataset")
  expect_error(report_dir(session$makeScope("upload")), "upload- is not inside a Dataset")
  pca <- session$makeScope("dataset_1")$makeScope("pca")
  expect_equal(report_dir(pca), file.path("www", session$token, "dataset_1"))
  comparison <- session$makeScope("dataset_12")$makeScope("differential")$makeScope("comparison_1")
  expect_equal(report_dir(comparison), file.path("www", session$token, "dataset_12"))
})

test_that("a Dataset's report starts with its lines, without the header, then its modules' lines", {
  session <- local_session()
  dataset_dir <- create_dataset_dir(session, "dataset_1", c("upload line", "selection line"))
  expect_equal(dataset_dir, file.path("www", session$token, "dataset_1"))
  fun_LogIt(session$makeScope("dataset_1")$makeScope("pca"), message = "pca line")
  dataset_report <- read_report(dataset_dir, "Report.md")
  expect_equal(dataset_report[dataset_report != ""], c("upload line", "selection line", "pca line"))
})

test_that("the lines of one Dataset stay out of another Dataset's report", {
  session <- local_session()
  create_dataset_dir(session, "dataset_1")
  create_dataset_dir(session, "dataset_2")
  fun_LogIt(session$makeScope("dataset_2")$makeScope("preprocessing"), message = "run of 2")
  expect_false("run of 2" %in% read_report("www", session$token, "dataset_1", "Report.md"))
  expect_true("run of 2" %in% read_report("www", session$token, "dataset_2", "Report.md"))
})

test_that("creating a Dataset's folder again removes what was in it; removing it deletes it", {
  session <- local_session()
  dir <- create_dataset_dir(session, "dataset_1", "first")
  fun_LogIt(session$makeScope("dataset_1")$makeScope("pca"), message = "pca line")
  writeLines("png", file.path(dir, "plot.png"))
  create_dataset_dir(session, "dataset_1", "second")
  report <- read_report(dir, "Report.md")
  expect_true("second" %in% report)
  expect_false(any(c("first", "pca line") %in% report))
  expect_false(file.exists(file.path(dir, "plot.png")))
  remove_dataset_dir(session, "dataset_1")
  expect_false(dir.exists(dir))
})

test_that("report files go into the module's report folder", {
  session <- local_session()
  pca <- session$makeScope("dataset_3")$makeScope("pca")
  expect_equal(report_file(pca, "plot.png"), file.path(getwd(), "www", session$token, "dataset_3", "plot.png"))
})
