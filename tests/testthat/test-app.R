# The server is tested through the same inputs the browser sends: pad events,
# toolbar buttons and the form inputs.

pad <- function(session, ...) {
  session$setInputs(pad_event = list(..., nonce = stats::runif(1)))
}

# E -> Y with confounder C, built the way a user would build it.
sketch_confounding <- function(session) {
  pad(session, type = "add", x = 1, y = 2)
  pad(session, type = "rename", id = "n1", name = "E")
  pad(session, type = "add", x = 3, y = 2)
  pad(session, type = "rename", id = "n2", name = "Y")
  pad(session, type = "add", x = 2, y = 1)
  pad(session, type = "rename", id = "n3", name = "C")
  pad(session, type = "connect", from = "n1", to = "n2")
  pad(session, type = "connect", from = "n3", to = "n1")
  pad(session, type = "connect", from = "n3", to = "n2")
}

test_that("the app starts empty and draws an empty pad", {
  shiny::testServer(app_server(), {
    session$flushReact()
    expect_identical(dag(), dag_new())
    expect_null(selection())
    state <- pad_state(dag(), selection(), edit_request())
    expect_identical(state$nodes, list())
    expect_identical(state$edges, list())
  })
})

test_that("pad events build a DAG", {
  shiny::testServer(app_server(), {
    sketch_confounding(session)
    expect_identical(unname(node_names(dag())), c("E", "Y", "C"))
    expect_named(dag()$edges, c("n1_n2", "n3_n1", "n3_n2"))

    pad(session, type = "move", id = "n3", x = 2, y = 4)
    expect_identical(dag()$nodes$n3$y, 4L)

    # a refused edit leaves the DAG alone
    before <- dag()
    pad(session, type = "move", id = "n3", x = 1, y = 2)
    pad(session, type = "connect", from = "n2", to = "n3")
    pad(session, type = "rename", id = "n3", name = "E")
    expect_identical(dag(), before)
  })
})

test_that("a new node is selected and offered for renaming", {
  shiny::testServer(app_server(), {
    pad(session, type = "add", x = 4, y = 4)
    expect_identical(selection(), list(type = "node", id = "n1"))
    expect_identical(edit_request()$id, "n1")
    session$setInputs(add_node = 1)
    expect_identical(selection()$id, "n2")
    expect_gt(edit_request()$n, 1)
  })
})

test_that("undo and redo walk the history, and a new edit drops the redo branch", {
  shiny::testServer(app_server(), {
    sketch_confounding(session)
    full <- dag()
    session$setInputs(undo = 1)
    expect_named(dag()$edges, c("n1_n2", "n3_n1"))
    session$setInputs(undo = 2)
    session$setInputs(redo = 1)
    expect_named(dag()$edges, c("n1_n2", "n3_n1"))
    pad(session, type = "undo")
    pad(session, type = "redo")
    pad(session, type = "redo")
    expect_identical(dag(), full)

    session$setInputs(undo = 3)
    pad(session, type = "move", id = "n3", x = 5, y = 5)
    session$setInputs(redo = 2)
    expect_named(dag()$edges, c("n1_n2", "n3_n1"))
    expect_identical(dag()$nodes$n3$x, 5L)
  })
})

test_that("inputs that only echo the current state don't touch the history", {
  shiny::testServer(app_server(), {
    sketch_confounding(session)
    session$setInputs(exposure = "n1", outcome = "n2", adjusted = NULL)
    session$setInputs(undo = 1)
    expect_identical(dag()$outcome, character())
    at <- history$at
    # what the browser sends back after the selects are refilled
    session$setInputs(exposure = "n1", outcome = "", adjusted = NULL)
    expect_identical(history$at, at)
    session$setInputs(redo = 1)
    expect_identical(dag()$outcome, "n2")
  })
})

test_that("exposure, outcome and adjustment come from the selectors", {
  shiny::testServer(app_server(), {
    sketch_confounding(session)
    session$setInputs(exposure = "n1", outcome = "n2")
    result <- diagnostics()
    expect_identical(result$adjustment_sets, list("C"))
    expect_identical(result$open_noncausal, "E <- C -> Y")
    session$setInputs(adjusted = "n3")
    expect_identical(diagnostics()$open_noncausal, character())
    expect_match(as.character(output$diagnostics$html), "Minimal sufficient adjustment sets", fixed = TRUE)

    # the outcome can't also be the exposure
    session$setInputs(exposure = "n2")
    expect_identical(dag()$outcome, character())
    expect_null(diagnostics())
  })
})

test_that("the Style inputs edit the selected item", {
  shiny::testServer(app_server(), {
    sketch_confounding(session)
    pad(session, type = "select", kind = "edge", id = "n3_n2")
    session$setInputs(edge_angle = -30, edge_color = "DarkRed", edge_lty = "dashed", edge_lwd = "thick")
    expect_identical(
      dag()$edges$n3_n2[c("angle", "color", "lty", "lwd")],
      list(angle = -30L, color = "DarkRed", lty = "dashed", lwd = "thick")
    )
    expect_identical(dag()$edges$n1_n2$color, "Black")

    pad(session, type = "select", kind = "node", id = "n3")
    session$setInputs(node_label = "$C_0$", node_fill = "Gold")
    expect_identical(dag()$nodes$n3$label, "$C_0$")
    expect_identical(dag()$nodes$n3$color_fill, "Gold")
    session$setInputs(node_name = "Confounder")
    expect_identical(dag()$nodes$n3$name, "Confounder")
    expect_identical(dag()$nodes$n3$label, "")

    # an emptied colour picker is ignored instead of clearing the colour
    session$setInputs(node_fill = "")
    expect_identical(dag()$nodes$n3$color_fill, "Gold")
  })
})

test_that("a value typed for one item isn't applied to the next selection", {
  shiny::testServer(app_server(), {
    sketch_confounding(session)
    pad(session, type = "select", kind = "node", id = "n1")
    pad(session, type = "select", kind = "node", id = "n2")
    # the browser now reports the fields it was refilled with for n2
    session$setInputs(node_name = "Y", node_label = "Y", node_fill = "White")
    expect_identical(unname(node_names(dag())), c("E", "Y", "C"))
  })
})

test_that("deleting the selection removes it and clears the selection", {
  shiny::testServer(app_server(), {
    sketch_confounding(session)
    pad(session, type = "select", kind = "edge", id = "n3_n2")
    session$setInputs(delete = 1)
    expect_named(dag()$edges, c("n1_n2", "n3_n1"))
    expect_null(selection())
    pad(session, type = "select", kind = "node", id = "n3")
    pad(session, type = "delete")
    expect_named(dag()$nodes, c("n1", "n2"))
    expect_named(dag()$edges, "n1_n2")
  })
})

test_that("figure options, examples and New DAG replace state as one undoable step", {
  shiny::testServer(app_server(), {
    session$setInputs(`example_selection-bias` = 1)
    expect_identical(dag(), example_dag("selection-bias"))
    session$setInputs(arrow = "hooks", font = "serif", padding = 6)
    expect_identical(dag()[c("arrow", "font", "padding")], list(arrow = "hooks", font = "serif", padding = 6))
    session$setInputs(padding = NA)
    expect_identical(dag()$padding, 6)

    session$setInputs(new_dag = 1)
    expect_length(dag()$nodes, 0)
    session$setInputs(undo = 1)
    expect_identical(dag()$arrow, "hooks")
  })
})

test_that("the preview sends the generated TikZ once edits settle", {
  shiny::testServer(app_server(), {
    sketch_confounding(session)
    session$elapse(300)
    spec <- preview()
    expect_identical(spec$tikz, dag_tikz(dag()))
    expect_identical(spec$libraries, "matrix,arrows,decorations.pathmorphing")
    expect_match(spec$preamble, "sfdefault", fixed = TRUE)
  })
})

test_that("a saved DAG is restored once, and only into an empty app", {
  saved <- as.character(dag_to_json(example_dag("classic-confounding")))
  shiny::testServer(app_server(), {
    session$setInputs(autosave = saved)
    expect_identical(dag(), example_dag("classic-confounding"))
    expect_true(autosave_ready())
    expect_identical(history$at, 1L)
  })
  shiny::testServer(app_server(), {
    session$setInputs(autosave = "{ not json")
    expect_identical(dag(), dag_new())
    expect_true(autosave_ready())
  })
})

test_that("opening a file loads it, and a bad file changes nothing", {
  good <- withr::local_tempfile(fileext = ".json")
  writeLines(dag_to_json(example_dag("mediator-with-confounding")), good)
  bad <- withr::local_tempfile(fileext = ".json")
  writeLines('{"nodes": "oops"}', bad)
  shiny::testServer(app_server(), {
    session$setInputs(open_file = list(datapath = bad))
    expect_identical(dag(), dag_new())
    session$setInputs(open_file = list(datapath = good))
    expect_identical(dag(), example_dag("mediator-with-confounding"))
  })
})

test_that("diagnostics_ui() words each outcome", {
  dag <- small_dag()
  html <- function(...) as.character(diagnostics_ui(...))
  expect_null(diagnostics_ui(dag_new(), NULL))
  expect_match(html(dag, NULL), "Choose an exposure and an outcome")
  expect_match(html(dag, dag_diagnostics(dag)), "{C}", fixed = TRUE)
  expect_match(html(dag, list(adjustment_sets = list(character()), open_causal = "E -> Y", open_noncausal = character())),
               "No adjustment is needed.", fixed = TRUE)
  expect_match(html(dag, list(adjustment_sets = list(), open_causal = character(), open_noncausal = character())),
               "No valid adjustment set exists", fixed = TRUE)
  adjusted <- dag_set_adjusted(dag, "n2")
  expect_match(html(adjusted, list(adjustment_sets = list(), open_causal = character(), open_noncausal = character())),
               "contains everything you adjusted for", fixed = TRUE)
  expect_match(html(dag, simpleError("boom")), "could not analyse", fixed = TRUE)
})

test_that("run_app() returns an app whose UI builds", {
  app <- run_app(pdf = FALSE)
  expect_s3_class(app, "shiny.appobj")
  ui <- as.character(app_ui(pdf = TRUE)(NULL))
  expect_match(ui, 'id="pad"', fixed = TRUE)
  expect_match(ui, 'id="preview_pdf"', fixed = TRUE)
  expect_no_match(as.character(app_ui(pdf = FALSE)(NULL)), 'id="preview_pdf"', fixed = TRUE)
})
