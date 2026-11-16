### Events and dialogs of the modules

# An event that fires on every emit(value), also for the same value twice (a
# reactiveVal only fires on a new value). Returns list(emit, event): `event`
# is a reactive giving the value of the emit, NULL before the first. Once the
# flush has passed the value on, `event` is NULL again, so that the stream
# keeps nothing (e.g. a removed Dataset's origin); observeEvent() ignores the
# NULL.
event_stream <- function(session = getDefaultReactiveDomain()){
  count <- reactiveVal(0)
  value <- NULL
  fire <- function(x){
    value <<- x
    count(isolate(count()) + 1)
  }
  list(
    emit = function(x){
      fire(x)
      session$onFlushed(function() fire(NULL))
    },
    event = eventReactive(count(), value)
  )
}

# "Don't show again" in a dialog, the input dont_show in the module's
# namespace `ns`; `skipped` says what happens instead, e.g. " (Keep both)"
dont_show_input <- function(ns, again = "Show this again", skipped = ""){
  radioButtons(ns("dont_show"), NULL, choices = setNames(
    c("no", "session", "always"),
    c(
      again, paste0("Don't show again in this session", skipped),
      paste0("Don't show again", skipped)
    )
  ))
}

# A module's dialog with dont_show_input(), in the module's `session` with
# its `input`. Returns
#   skipped(): TRUE when the dialog is not to show: "Don't show again" in
#     this session, or for good (the cookie skip-<module id>, which the page
#     reads into the module's input skip on start, javascript_functions.js)
#   remember(): keeps the answer in input$dont_show
skippable_prompt <- function(input, session){
  id <- sub("-$", "", session$ns(""))
  skip_session <- FALSE
  list(
    skipped = function() skip_session || isTRUE(input$skip),
    remember = function(){
      choice <- input$dont_show %||% "no"
      if (choice == "always") shinyjs::runjs(sprintf("setCookie('skip-%s', 'true', 3650)", id))
      if (choice != "no") skip_session <<- TRUE
    }
  )
}
