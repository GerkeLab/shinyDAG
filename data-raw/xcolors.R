# The 151 colour names of the xcolor package's `svgnames` option, with the hex
# value and a readable text colour for showing each one as a swatch.
# Source: svgnam.def from the xcolor package (r, g, b on a 0-1 scale).

xcolors <- read.csv("data-raw/xcolors.csv", stringsAsFactors = FALSE)

# Black or white, whichever contrasts more (WCAG relative luminance).
contrast_text <- function(r, g, b) {
  lin <- function(v) ifelse(v <= 0.03928, v / 12.92, ((v + 0.055) / 1.055)^2.4)
  lum <- 0.2126 * lin(r) + 0.7152 * lin(g) + 0.0722 * lin(b)
  ifelse(lum > 0.179, "#000000", "#FFFFFF")
}

xcolors <- data.frame(
  color = xcolors$color,
  hex = grDevices::rgb(xcolors$r, xcolors$g, xcolors$b, maxColorValue = 1),
  text = contrast_text(xcolors$r, xcolors$g, xcolors$b),
  stringsAsFactors = FALSE
)

usethis::use_data(xcolors, internal = TRUE, overwrite = TRUE)
