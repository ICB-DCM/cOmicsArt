# Adds a "Copy to clipboard" button (the plot as PNG) to the mode bar; reports to input$plot_copied_status
# as "<plot_id>_success_<timestamp>" or "<plot_id>_error_clipboard_<timestamp>".
add_plotly_clipboard <- function(plotly_obj,
                                  plot_id,
                                  additional_buttons = NULL,
                                  buttons_to_remove = c('toImage')) {
  if (!inherits(plotly_obj, "plotly")) {
    stop("plotly_obj must be a plotly object")
  }
  if (!is.character(plot_id) || length(plot_id) != 1) {
    stop("plot_id must be a single character string")
  }

  buttons_json <- jsonlite::toJSON(buttons_to_remove, auto_unbox = FALSE)

  js_code <- sprintf("
    function(el, x) {
      Plotly.newPlot(el, x.data, x.layout, {
        modeBarButtonsToAdd: [{
          name: 'Copy to clipboard',
          icon: Plotly.Icons.camera,
          click: function(gd) {
            Plotly.toImage(gd, {format: 'png'}).then(function(url) {
              fetch(url)
                .then(res => res.blob())
                .then(blob => {
                  navigator.clipboard.write([
                    new ClipboardItem({ [blob.type]: blob })
                  ]).then(function() {
                    Shiny.setInputValue('plot_copied_status', '%s_success_' + Date.now(), {priority: 'event'});
                  }).catch(function(err) {
                    Shiny.setInputValue('plot_copied_status', '%s_error_clipboard_' + Date.now(), {priority: 'event'});
                  });
                });
            });
          }
        }],
        modeBarButtonsToRemove: %s
      });
    }
  ", plot_id, plot_id, buttons_json)

  htmlwidgets::onRender(plotly_obj, js_code)
}

apply_standard_plotly_layout <- function(plotly_obj, font_size = 15, ...) {
  plotly::layout(
    plotly_obj,
    yaxis = list(tickfont = list(size = font_size)),
    xaxis = list(tickfont = list(size = font_size)),
    ...
  )
}

create_clipboard_plotly <- function(gg_plot,
                                     plot_id,
                                     font_size = 15,
                                     tooltip = "all",
                                     ...) {
  p <- plotly::ggplotly(gg_plot, tooltip = tooltip, ...)

  p <- apply_standard_plotly_layout(p, font_size = font_size)

  add_plotly_clipboard(p, plot_id = plot_id)
}
