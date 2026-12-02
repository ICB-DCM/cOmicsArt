# Color Palette ----------------------------------------------------------------

# Primary background color (light green with transparency)
COMICSART_PRIMARY_BG <- "#70BF4F47"

# Primary text color (white)
COMICSART_PRIMARY_TEXT <- "#ffffff"

# Secondary background color (white)
COMICSART_SECONDARY_BG <- "white"

# Secondary text color (black)
COMICSART_SECONDARY_TEXT <- "black"

# Border color (black)
COMICSART_BORDER_COLOR <- "#000000"

# Link color (black)
COMICSART_LINK_COLOR <- "black"

# Transparent background
COMICSART_TRANSPARENT_BG <- "transparent"

# Loading/waiter overlay color (blue with transparency)
COMICSART_WAITER_COLOR <- "#3897F147"

# Button Styles ----------------------------------------------------------------

# Primary button style (green background, white text)
STYLE_PRIMARY_BUTTON <- sprintf(
  "color: %s; background-color: %s; border-color: %s",
  COMICSART_PRIMARY_TEXT,
  COMICSART_PRIMARY_BG,
  COMICSART_BORDER_COLOR
)

# The step button at the end of a tab ("Add as Dataset") light green, bold, rounded, with a shadow
STYLE_STEP_BUTTON <- paste(
  "background-color: #70BF4F47;",
  "color: black;",
  "border: 2px solid darkgrey;",
  "font-size: 15px;",
  "font-weight: bold;",
  "box-shadow: 3px 3px 5px rgba(255, 0, 0, 0.2);",
  "padding: 5px 5px;",
  "border-radius: 10px;"
)

# Secondary button style (white background, black text)
STYLE_SECONDARY_BUTTON <- sprintf(
  "color: %s; background-color: %s; border-color: %s",
  COMICSART_SECONDARY_TEXT,
  COMICSART_SECONDARY_BG,
  COMICSART_BORDER_COLOR
)

# Transparent button style (no background, black text)
STYLE_TRANSPARENT_BUTTON <- sprintf(
  "color: %s; background-color: %s; border-color: %s",
  COMICSART_SECONDARY_TEXT,
  COMICSART_TRANSPARENT_BG,
  COMICSART_TRANSPARENT_BG
)

# Link Styles ------------------------------------------------------------------

STYLE_UNDERLINED_LINK <- "font-size: 18px; color: black; text-decoration: underline;"

# Layout Styles ----------------------------------------------------------------

STYLE_HORIZONTAL_LINE <- "border-top: 1px solid #858585;"

# Helper Functions -------------------------------------------------------------

get_button_style <- function(type = "primary") {
  switch(type,
    primary = STYLE_PRIMARY_BUTTON,
    secondary = STYLE_SECONDARY_BUTTON,
    transparent = STYLE_TRANSPARENT_BUTTON,
    stop("Unknown button type: ", type, ". Use 'primary', 'secondary', or 'transparent'.")
  )
}

get_styled_hr <- function() {
  hr(style = STYLE_HORIZONTAL_LINE)
}
