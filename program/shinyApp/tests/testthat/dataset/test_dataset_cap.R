# The soft cap between "Add as Dataset" and the registry
# (dataset_cap_server()): beyond max_datasets() a warning, "Add anyway" and
# "Don't show again"

# The cap's arguments with `n` Datasets: request(origin, replace) is an
# "Add as Dataset" of `origin` replacing the Datasets `replace`, as often as
# it is called
cap_args <- function(n){
  click <- reactiveVal(NULL)
  list(
    n = reactiveVal(n),
    requested = reactive(req(click())$request),
    request = function(origin, replace = character(0)) click(list(
      request = list(origin = origin, replace = replace), n = (click()$n %||% 0) + 1
    ))
  )
}

# testServer() on the cap with a cap of `max`; `expr` runs with `n` (the
# number of Datasets, a reactiveVal), `request(origin, replace)`, `added`
# (the origins passed so far) and `seen` (local_cap_ui())
test_cap <- function(expr, n = 1, max = 1){
  expr <- substitute(expr)
  test_env <- parent.frame()
  seen <- local_cap_ui()
  withr::local_options(cOmicsArt.max_datasets = max)
  args <- cap_args(n)
  eval(bquote(testServer(dataset_cap_server, args = .(args[c("n", "requested")]), {
    seen <- .(seen)
    n <- .(args$n)
    added <- list()
    observeEvent(session$returned(), added[[length(added) + 1]] <<- session$returned()$origin)
    request <- function(origin, replace = character(0)) {
      .(args$request)(origin, replace)
      session$flushReact()
    }
    .(expr)
  })), test_env)
}

test_that("below the cap an origin passes at once, also the same one twice", {
  test_cap(n = 0, max = 2, {
    request("a")
    request("a")
    expect_equal(added, list("a", "a"))
    expect_equal(seen$modals, 0)
  })
})

test_that("at the cap a warning: Cancel passes nothing, 'Add anyway' the waiting origin, once", {
  test_cap({
    request("a")
    expect_equal(seen$modals, 1)
    expect_length(added, 0)
    # Cancel only closes the dialog; the next "Add" asks again
    request("b")
    expect_equal(seen$modals, 2)
    session$setInputs(add_anyway = 1)
    expect_equal(added, list("b"))
    # a second click adds nothing
    session$setInputs(add_anyway = 2)
    expect_equal(added, list("b"))
    # shown again: the default choice
    n(2)
    request("c")
    expect_equal(seen$modals, 3)
  })
})

test_that("'Don't show again' skips the warning for this session or, by a cookie, for good", {
  test_cap({
    request("a")
    session$setInputs(dont_show = "session", add_anyway = 1)
    request("b")
    expect_equal(added, list("a", "b"))
    expect_equal(seen$modals, 1)
    expect_length(seen$js, 0)
  })
  test_cap({
    request("a")
    session$setInputs(dont_show = "always", add_anyway = 1)
    expect_match(seen$js, sprintf("setCookie('skip-%s'", sub("-$", "", session$ns(""))), fixed = TRUE)
    request("b")
    expect_equal(seen$modals, 1)
  })
  # the cookie, read when the page starts
  test_cap({
    session$setInputs(skip = TRUE)
    request("a")
    expect_equal(added, list("a"))
    expect_equal(seen$modals, 0)
  })
})

test_that("the Datasets a request replaces don't count", {
  test_cap(n = 2, max = 2, {
    request("a", replace = "dataset_1")
    expect_equal(added, list("a"))
    expect_equal(seen$modals, 0)
    request("b")
    expect_equal(seen$modals, 1)
  })
})

test_that("Cancel lets go of the waiting origin, and so does the stream once it passed one on", {
  test_cap({
    request("a")
    session$setInputs(cancel = 1)
    # a late "Add anyway" finds no waiting origin
    session$setInputs(add_anyway = 1)
    expect_length(added, 0)
    request("b")
    session$setInputs(add_anyway = 2)
    expect_equal(added, list("b"))
    session$flushReact()
    expect_null(session$returned())
  })
})
