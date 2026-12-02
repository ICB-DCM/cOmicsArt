# Button Components ------------------------------------------------------------

# Green background, for the main actions.
primary_action_button <- function(inputId, label, icon_name = NULL,
                                   full_width = FALSE, width = NULL, ...) {
  icon_obj <- if (!is.null(icon_name)) icon(icon_name) else NULL

  if (is.null(width)) {
    width <- if (full_width) "100%" else NULL
  }

  actionButton(
    inputId = inputId,
    label = label,
    icon = icon_obj,
    width = width,
    style = STYLE_PRIMARY_BUTTON,
    ...
  )
}

# White background, for less prominent actions.
secondary_action_button <- function(inputId, label, icon_name = NULL,
                                     full_width = FALSE, width = NULL, ...) {
  icon_obj <- if (!is.null(icon_name)) icon(icon_name) else NULL

  if (is.null(width)) {
    width <- if (full_width) "100%" else NULL
  }

  actionButton(
    inputId = inputId,
    label = label,
    icon = icon_obj,
    width = width,
    style = STYLE_SECONDARY_BUTTON,
    ...
  )
}

# No background, for toggles or minimal actions.
transparent_action_button <- function(inputId, label, icon_name = NULL,
                                       full_width = FALSE, width = NULL, ...) {
  icon_obj <- if (!is.null(icon_name)) icon(icon_name) else NULL

  if (is.null(width)) {
    width <- if (full_width) "100%" else NULL
  }

  actionButton(
    inputId = inputId,
    label = label,
    icon = icon_obj,
    width = width,
    style = STYLE_TRANSPARENT_BUTTON,
    ...
  )
}

# Download Components ----------------------------------------------------------

download_button_with_help <- function(outputId, label, help_content = NULL,
                                        class = "btn-default", ...) {
  btn <- downloadButton(
    outputId = outputId,
    label = label,
    class = class,
    ...
  )

  if (!is.null(help_content)) {
    if (requireNamespace("shinyhelper", quietly = TRUE)) {
      btn <- btn %>% shinyhelper::helper(type = "markdown", content = help_content)
    } else {
      warning("shinyhelper package not available. Helper not attached to download button.")
    }
  }

  btn
}

# Input Components -------------------------------------------------------------

standard_select_input <- function(inputId, label, choices, selected = "",
                                   width = "80%", multiple = FALSE, ...) {
  selectInput(
    inputId = inputId,
    label = label,
    choices = choices,
    selected = selected,
    width = width,
    multiple = multiple,
    ...
  )
}

standard_file_input <- function(inputId, label, accept = c(".csv"),
                                 width = "80%", ...) {
  shiny::fileInput(
    inputId = inputId,
    label = label,
    accept = accept,
    width = width,
    ...
  )
}

# Layout Components ------------------------------------------------------------

triple_button_layout <- function(ids, label, class = "btn-default",
                                  type = "action", ...) {
  if (length(ids) != 3) {
    stop("ids must be a vector of length 3")
  }

  if (type == "download") {
    button_fn <- function(id) {
      downloadButton(outputId = id, label = label, class = class, ...)
    }
  } else {
    button_fn <- function(id) {
      actionButton(inputId = id, label = label, class = class, ...)
    }
  }

  splitLayout(
    button_fn(ids[1]),
    button_fn(ids[2]),
    button_fn(ids[3])
  )
}

# Clipboard Button Components --------------------------------------------------

# Works with the generic JavaScript clipboard handler through its
# data-clipboard-plot attribute (no JS code needed).
clipboard_button <- function(inputId, plot_id, label = "Copy plot",
                              icon_name = "copy", class = "btn-primary", ...) {
  actionButton(
    inputId = inputId,
    label = label,
    icon = icon(icon_name),
    class = class,
    `data-clipboard-plot` = plot_id,  # This attribute triggers JS handler
    ...
  )
}

# Like clipboard_button(), for two plots: the JavaScript handler
# (copyBothPlotsToClipboardCombined()) copies them as one image, the first
# above the second.
clipboard_pair_button <- function(inputId, first_plot_id, second_plot_id,
                                  label = "Copy both plots", icon_name = "copy",
                                  class = "btn-primary", ...) {
  actionButton(
    inputId = inputId,
    label = label,
    icon = icon(icon_name),
    class = class,
    # the attributes trigger the JS handler
    `data-clipboard-raw-plot` = first_plot_id,
    `data-clipboard-processed-plot` = second_plot_id,
    ...
  )
}

# Helper Attachment ------------------------------------------------------------

attach_helper <- function(ui_element, content, type = "markdown", ...) {
  if (requireNamespace("shinyhelper", quietly = TRUE)) {
    ui_element %>% shinyhelper::helper(type = type, content = content, ...)
  } else {
    warning("shinyhelper package not available. Helper not attached.")
    ui_element
  }
}
