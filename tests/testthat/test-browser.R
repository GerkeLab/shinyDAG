# One pass through the app in a real browser. The server logic is covered in
# test-app.R; this checks the JavaScript that connects the page to it.

test_that("the sketch pad and the form inputs work in a browser", {
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  skip_if_not_installed("chromote")
  skip_if(
    inherits(try(chromote::find_chrome(), silent = TRUE), "try-error") || is.null(chromote::find_chrome()),
    "Chrome is not installed"
  )

  # Chrome leaves a scratch folder in the temp directory, which R CMD check
  # reports as detritus on Linux. Inside this session's own temp folder it is
  # removed when R exits.
  withr::local_envvar(TMPDIR = tempdir())

  # The app starts in a separate R process, which has to load shinyDAG itself.
  app <- shinytest2::AppDriver$new(
    function() {
      library(shinyDAG)
      run_app(pdf = FALSE)
    },
    name = "shinydag", load_timeout = 30000, timeout = 10000
  )
  withr::defer(app$stop())

  count <- function(selector) {
    app$get_js(sprintf("document.querySelectorAll('%s').length", selector))
  }
  pad_event <- function(json) {
    app$run_js(sprintf(
      "Shiny.setInputValue('pad_event', Object.assign({nonce: Math.random()}, %s), {priority: 'event'});",
      json
    ))
    app$wait_for_idle()
  }
  dag <- function() app$get_value(export = "dag")

  app$wait_for_js("document.querySelector('#pad svg') !== null")
  expect_identical(count("#pad [data-node]"), 0L)

  # the toolbar button adds a node and opens the rename field on it
  app$click("add_node")
  app$wait_for_js("document.querySelector('.shinydag-pad-rename') !== null")
  app$run_js("
    const field = document.querySelector('.shinydag-pad-rename');
    field.value = 'Exposure';
    field.dispatchEvent(new KeyboardEvent('keydown', {key: 'Enter', bubbles: true}));
  ")
  app$wait_for_idle()
  expect_identical(unname(node_names(dag())), "Exposure")
  expect_identical(app$get_js("document.querySelector('#pad [data-node] title').textContent"), "Exposure")

  pad_event("{type: 'add', x: 5, y: 5}")
  pad_event("{type: 'rename', id: 'n2', name: 'Outcome'}")
  pad_event("{type: 'connect', from: 'n1', to: 'n2'}")
  expect_identical(count("#pad [data-node]"), 2L)
  expect_identical(count("#pad [data-edge]"), 1L)

  # R refills the form inputs after every change; none of that may come back
  # as an edit, which would show up as extra history
  pad_event("{type: 'select', kind: 'node', id: 'n2'}")
  pad_event("{type: 'select', kind: 'node', id: 'n1'}")
  expect_identical(app$get_js("document.getElementById('inspector_item').value"), "node:n1")
  expect_identical(app$get_js("document.getElementById('node_name').value"), "Exposure")
  steps <- app$get_value(export = "history_at")

  # a change the user makes does arrive, tagged with the item it belongs to
  app$run_js("document.getElementById('node_fill').selectize.setValue('Gold');")
  app$run_js("document.getElementById('exposure').selectize.setValue('n1');")
  app$wait_for_idle()
  expect_identical(dag()$nodes$n1$color_fill, "Gold")
  expect_identical(dag()$nodes$n2$color_fill, "White")
  expect_identical(dag()$exposure, "n1")
  expect_identical(app$get_value(export = "history_at"), steps + 2L)
  expect_identical(count("#pad .node.exposure"), 1L)

  # undo puts the inputs back without creating history
  app$click("undo")
  app$click("undo")
  app$wait_for_idle()
  expect_identical(app$get_js("document.getElementById('node_fill').selectize.getValue()"), "White")
  expect_identical(app$get_js("document.getElementById('exposure').selectize.getValue()"), "")
  expect_identical(app$get_value(export = "history_at"), steps)
  expect_false(app$get_js("document.getElementById('redo').disabled"))
})
