# The screenshot in the README: the Build page showing the bundled example
# taken from Hernán et al. (2004), Figure 6A.
#
#   Rscript data-raw/readme-figures.R
#
# Run from the package root. Needs Chrome, shinytest2 and internet access,
# because the preview's TeX engine is downloaded when the page loads.

# shinytest2 starts a function app in a second R process and loads the package
# under development there, but only when it is loaded here first.
pkgload::load_all(quiet = TRUE)

app <- shinytest2::AppDriver$new(
  function() {
    library(shinyDAG)
    run_app(pdf = FALSE)
  },
  name = "readme", width = 1280, height = 900, load_timeout = 30000
)

app$wait_for_js("document.querySelector('#pad svg') !== null")
app$click("example_differential-loss-to-follow-up")
app$wait_for_js(
  "document.getElementById('preview').dataset.status === 'ok'",
  timeout = 120000
)
app$wait_for_idle()

file <- file.path("man", "figures", "README-app.png")
dir.create(dirname(file), showWarnings = FALSE)
unlink(file) # get_screenshot() won't overwrite
app$get_screenshot(file, selector = "scrollable_area", screenshot_args = list(scale = 2))
app$stop()
