# tests for the Selection module in R/selection/server.R
lipids <- test_data("Lipidomics")

test_that("the module selects samples and entities by annotation", {
  testServer(selection_server, args = list(
    upload = reactive(test_upload(lipids, "Lipidomics"))
  ), {
    # before any choice: everything
    expect_equal(dim(session$returned$selected()$data), c(660, 28))
    session$setInputs(
      providedSampleAnnotationTypes = "diet",
      sample_selection = c("CD_CD_HFD", "HFD_HFD_CD"),
      providedRowAnnotationTypes = "CLASS",
      row_selection = c("TACG_sat", "PETA", "DACG")
    )
    selected <- session$returned$selected()
    expect_equal(dim(selected$data), c(297, 12))
    expect_length(selected$params$row_ids, 297)
    expect_equal(selected$params$sample_values, c("CD_CD_HFD", "HFD_HFD_CD"))
    expect_equal(session$returned$inputs()$sample_type, "diet")
  })
})

test_that("the choices follow the chosen annotation column and a new Upload", {
  upload <- reactiveVal(test_upload(lipids, "Lipidomics"))
  testServer(selection_server, args = list(upload = upload), {
    session$setInputs(providedSampleAnnotationTypes = "diet")
    expect_match(output$sample_selection_ui$html, "HFD_HFD_CD", fixed = TRUE)
    session$setInputs(providedRowAnnotationTypes = "CLASS")
    expect_match(output$row_selection_ui$html, "TACG_sat", fixed = TRUE)
    # a new Upload with other annotation
    other <- lipids[, 1:4]
    SummarizedExperiment::colData(other)$diet <- c("p", "p", "q", "q")
    upload(test_upload(other, "Lipidomics", key = "upload_2"))
    session$flushReact()
    expect_match(output$sample_selection_ui$html, "\"q\"", fixed = TRUE)
    expect_no_match(output$sample_selection_ui$html, "HFD_HFD_CD", fixed = TRUE)
  })
})

test_that("a new Upload without the chosen annotation column waits for the new columns", {
  upload <- reactiveVal(test_upload(lipids, "Lipidomics"))
  testServer(selection_server, args = list(upload = upload), {
    session$setInputs(providedSampleAnnotationTypes = "diet", providedRowAnnotationTypes = "CLASS")
    # the new Upload has neither column; the inputs still hold the old ones
    # until the browser gets the new choices
    other <- lipids[, 1:4]
    SummarizedExperiment::colData(other)$diet <- NULL
    SummarizedExperiment::rowData(other)$CLASS <- NULL
    upload(test_upload(other, "Lipidomics", key = "upload_2"))
    session$flushReact()
    expect_error(output$sample_selection_ui, class = "shiny.silent.error")
    expect_error(output$row_selection_ui, class = "shiny.silent.error")
  })
})

test_that("nothing is selected before an Upload", {
  testServer(selection_server, args = list(
    upload = reactive(NULL)
  ), {
    expect_error(session$returned$selected(), class = "shiny.silent.error")
  })
})

test_that("'Add as Dataset' asks for a Dataset of the Selection", {
  testServer(selection_server, args = list(
    upload = reactive(test_upload(lipids, "Lipidomics"))
  ), {
    session$setInputs(add_dataset = 0)
    before <- session$returned$add()
    session$setInputs(add_dataset = 1)
    expect_false(identical(session$returned$add(), before))
  })
})

test_that("restore() shows a Selection whenever its Upload is the current one", {
  upload <- reactiveVal(test_upload(lipids, "Lipidomics", key = "upload_1"))
  testServer(selection_server, args = list(upload = upload), {
    # restored before its Upload is back: no matter in which order
    session$returned$restore(list(
      sample_type = "diet", sample_values = c("CD_CD_HFD", "HFD_HFD_CD"),
      row_type = "CLASS", row_values = c("PETA", "DACG")
    ), key = "upload_2")
    session$flushReact()
    expect_no_match(output$providedRowAnnotationTypes_ui$html, '"selectedValue":"CLASS"', fixed = TRUE)
    upload(test_upload(lipids, "Lipidomics", key = "upload_2"))
    session$flushReact()
    expect_match(output$providedSampleAnnotationTypes_ui$html, '<option value="diet" selected>', fixed = TRUE)
    expect_match(output$providedRowAnnotationTypes_ui$html, '"selectedValue":"CLASS"', fixed = TRUE)
    # the values once the browser has the restored columns
    session$setInputs(providedSampleAnnotationTypes = "diet", providedRowAnnotationTypes = "CLASS")
    expect_match(output$sample_selection_ui$html, '<option value="HFD_HFD_CD" selected>', fixed = TRUE)
    expect_no_match(output$sample_selection_ui$html, '<option value="all" selected>', fixed = TRUE)
    expect_match(output$row_selection_ui$html, '"selectedValue":["PETA","DACG"]', fixed = TRUE)

    # another Upload: the defaults
    upload(test_upload(lipids, "Lipidomics", key = "upload_3"))
    session$flushReact()
    expect_match(output$sample_selection_ui$html, '<option value="all" selected>', fixed = TRUE)
  })
})

test_that("restored values: on their column and among the choices, else all", {
  expect_equal(restored_values("diet", "diet", c("a", "b"), c("all", "a", "b")), c("a", "b"))
  expect_equal(restored_values("diet", "diet", c("a", "z"), c("all", "a", "b")), "all")
  expect_equal(restored_values("ID", "diet", "a", c("all", "a")), "all")
  expect_equal(restored_values("diet", NULL, NULL, c("all", "a")), "all")
})
