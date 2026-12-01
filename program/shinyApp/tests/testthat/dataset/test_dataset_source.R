# "Add as Dataset" of an Upload other Datasets are of (dataset_source_server()):
# Replace the ticked ones or Keep both, and "Don't show again"

# Datasets dataset_1 (Lipidomics_1) and dataset_2 (Lipidomics_2) of the
# Upload upload_1, dataset_3 of upload_2
source_datasets <- function(){
  dataset <- function(id, name, key) list(id = id, name = name, origin = list(upload = list(key = key)))
  reactiveVal(list(
    dataset_1 = dataset("dataset_1", "Lipidomics_1", "upload_1"),
    dataset_2 = dataset("dataset_2", "Lipidomics_2", "upload_1"),
    dataset_3 = dataset("dataset_3", "Metabolomics_3", "upload_2")
  ))
}

# testServer() on the module; `expr` runs with `request(key)` (an
# "Add as Dataset" of the Upload `key`), `passed` (the requests passed so
# far), `datasets` (a reactiveVal) and `seen` (local_cap_ui())
test_source <- function(expr){
  expr <- substitute(expr)
  test_env <- parent.frame()
  seen <- local_cap_ui()
  datasets <- source_datasets()
  click <- reactiveVal(NULL)
  args <- list(datasets = reactive(datasets()), requested = reactive(req(click())$origin))
  eval(bquote(testServer(dataset_source_server, args = .(args), {
    seen <- .(seen)
    datasets <- .(datasets)
    passed <- list()
    observeEvent(session$returned(), passed[[length(passed) + 1]] <<- session$returned())
    request <- function(key) {
      .(click)(list(origin = list(upload = list(key = key)), n = (.(click)()$n %||% 0) + 1))
      session$flushReact()
    }
    .(expr)
  })), test_env)
}

test_that("an Upload no Dataset is of passes at once, with nothing to replace", {
  test_source({
    request("upload_9")
    expect_equal(passed, list(list(origin = list(upload = list(key = "upload_9")), replace = character(0))))
    expect_equal(seen$modals, 0)
  })
})

test_that("the same Upload asks, listing its Datasets unticked", {
  test_source({
    request("upload_1")
    expect_equal(seen$modals, 1)
    expect_length(passed, 0)
    expect_match(seen$modal_text, "Lipidomics_1", fixed = TRUE)
    expect_match(seen$modal_text, "Lipidomics_2", fixed = TRUE)
    expect_no_match(seen$modal_text, "Metabolomics_3", fixed = TRUE)
    expect_match(seen$modal_text, 'value="dataset_1"/>', fixed = TRUE)
    expect_no_match(seen$modal_text, 'value="dataset_[0-9]" checked', perl = TRUE)
    expect_match(seen$modal_text, "memory", fixed = TRUE)
  })
})

test_that("Replace passes the ticked Datasets still there, once; Keep both none", {
  test_source({
    request("upload_1")
    session$setInputs(replace = c("dataset_1", "dataset_2"))
    datasets(datasets()[c("dataset_1", "dataset_3")])
    session$setInputs(replace_ticked = 1)
    expect_equal(passed[[1]]$replace, "dataset_1")
    session$setInputs(replace_ticked = 2)
    expect_length(passed, 1)

    request("upload_1")
    session$setInputs(replace = "dataset_1", keep = 1)
    expect_equal(passed[[2]]$replace, character(0))
  })
})

test_that("'Don't show again' keeps both without asking, for the session or by a cookie for good", {
  test_source({
    request("upload_1")
    session$setInputs(dont_show = "session", keep = 1)
    request("upload_1")
    expect_length(passed, 2)
    expect_equal(seen$modals, 1)
    expect_length(seen$js, 0)
  })
  test_source({
    request("upload_1")
    session$setInputs(dont_show = "always", replace = "dataset_2", replace_ticked = 1)
    expect_match(seen$js, sprintf("setCookie('skip-%s'", sub("-$", "", session$ns(""))), fixed = TRUE)
    expect_equal(passed[[1]]$replace, "dataset_2")
    request("upload_1")
    expect_equal(passed[[2]]$replace, character(0))
    expect_equal(seen$modals, 1)
  })
  # the cookie, read when the page starts
  test_source({
    session$setInputs(skip = TRUE)
    request("upload_1")
    expect_length(passed, 1)
    expect_equal(seen$modals, 0)
  })
})

test_that("Cancel lets go of the waiting origin, and so does the stream once it passed one on", {
  test_source({
    request("upload_1")
    session$setInputs(cancel = 1)
    # a late "Keep both" finds no waiting origin
    session$setInputs(keep = 1)
    expect_length(passed, 0)
    request("upload_9")
    expect_length(passed, 1)
    session$flushReact()
    expect_null(session$returned())
  })
})
