# The server is tested through the same inputs the browser sends: pad events,
# toolbar buttons and the form inputs.

pad <- function(session, ...) {
  session$setInputs(pad_event = list(..., nonce = stats::runif(1)))
}

# A change to one of the form inputs, as app.js reports it.
form <- function(session, name, value, item = "") {
  session$setInputs(edit = list(name = name, value = value, item = item, nonce = stats::runif(1)))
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

test_that("exposure, outcome and adjustment come from the selectors", {
  shiny::testServer(app_server(), {
    sketch_confounding(session)
    form(session, "exposure", "n1")
    form(session, "outcome", "n2")
    result <- diagnostics()
    expect_identical(result$adjustment_sets, list("C"))
    expect_identical(result$open_noncausal, "E <- C -> Y")
    form(session, "adjusted", list("n3"))
    expect_identical(diagnostics()$open_noncausal, character())
    expect_match(as.character(output$diagnostics$html), "Minimal sufficient adjustment sets", fixed = TRUE)
    expect_match(as.character(output$diagnostics$html), "for the total effect", fixed = TRUE)
    form(session, "adjusted", NULL)
    expect_identical(dag()$adjusted, character())

    # the outcome can't also be the exposure
    form(session, "exposure", "n2")
    expect_identical(dag()$outcome, character())
    expect_null(diagnostics())
    form(session, "exposure", "")
    expect_identical(dag()$exposure, character())
  })
})

test_that("the Style inputs edit the item they were showing", {
  shiny::testServer(app_server(), {
    sketch_confounding(session)
    pad(session, type = "select", kind = "edge", id = "n3_n2")
    form(session, "edge_angle", -30, "edge:n3_n2")
    form(session, "edge_color", "DarkRed", "edge:n3_n2")
    form(session, "edge_lty", "dashed", "edge:n3_n2")
    form(session, "edge_lwd", "thick", "edge:n3_n2")
    expect_identical(
      dag()$edges$n3_n2[c("angle", "color", "lty", "lwd")],
      list(angle = -30L, color = "DarkRed", lty = "dashed", lwd = "thick")
    )
    expect_identical(dag()$edges$n1_n2$color, "Black")

    pad(session, type = "select", kind = "node", id = "n3")
    form(session, "node_label", "$C_0$", "node:n3")
    form(session, "node_fill", "Gold", "node:n3")
    expect_identical(dag()$nodes$n3$label, "$C_0$")
    expect_identical(dag()$nodes$n3$color_fill, "Gold")
    form(session, "node_name", "Confounder", "node:n3")
    expect_identical(dag()$nodes$n3$name, "Confounder")
    expect_identical(dag()$nodes$n3$label, "")
  })
})

test_that("an edit goes to the item the inputs showed, even after the selection moved", {
  shiny::testServer(app_server(), {
    sketch_confounding(session)
    pad(session, type = "select", kind = "node", id = "n1")
    pad(session, type = "select", kind = "node", id = "n2")
    # typed while the inputs still showed n1, delivered after n2 was selected
    form(session, "node_fill", "Gold", "node:n1")
    expect_identical(dag()$nodes$n1$color_fill, "Gold")
    expect_identical(dag()$nodes$n2$color_fill, "White")
  })
})

test_that("edits that can't be used change nothing", {
  shiny::testServer(app_server(), {
    sketch_confounding(session)
    before <- dag()
    form(session, "node_fill", "", "node:n1")           # emptied color picker
    form(session, "node_fill", "Gold", "node:n99")      # the node is gone
    form(session, "node_fill", "Gold", "")              # nothing was selected
    form(session, "edge_angle", 30, "node:n1")          # wrong kind of item
    form(session, "node_name", "", "node:n1")           # a name is required
    form(session, "node_name", "Y", "node:n1")          # the name is taken
    form(session, "padding", NA)
    form(session, "exposure", "n99")
    form(session, "not_an_input", "x")
    expect_identical(dag(), before)
  })
})

test_that("an edit that matches the DAG doesn't refill the inputs", {
  shiny::testServer(app_server(), {
    sketch_confounding(session)
    form(session, "exposure", "n1")
    before <- resync()
    # what a refill would send back if the browser reported it
    form(session, "exposure", "n1")
    form(session, "outcome", "")
    form(session, "adjusted", NULL)
    form(session, "arrow", "stealth")
    form(session, "padding", 0)
    form(session, "node_name", "E", "node:n1")
    form(session, "node_label", "E", "node:n1")
    form(session, "edge_angle", 0, "edge:n1_n2")
    expect_identical(resync(), before)

    # ...but an input left showing something else is put back
    form(session, "node_name", "  E  ", "node:n1")
    expect_identical(resync(), before + 1L)
    form(session, "node_label", "", "node:n1")
    form(session, "node_fill", "", "node:n1")
    form(session, "exposure", "n99")
    expect_identical(resync(), before + 4L)
  })
})

test_that("form_value() and same_form_value() describe what an input shows", {
  dag <- dag_style_node(small_dag(), "n2", label = "$M$")
  expect_identical(form_value(dag, "exposure"), "n1")
  expect_identical(form_value(dag, "node_label", "node:n2"), "$M$")
  expect_identical(form_value(dag, "node_label", "node:n1"), "E")
  expect_identical(form_value(dag, "edge_angle", "edge:n4_n3"), 0L)
  expect_null(form_value(dag, "node_name", "node:n99"))
  expect_null(form_value(dag, "nonsense"))
  expect_true(same_form_value("", character()))
  expect_true(same_form_value(list("n4", "n2"), c("n2", "n4")))
  expect_true(same_form_value(30, 30L))
  expect_false(same_form_value("", "E"))
  expect_false(same_form_value(NULL, "E"))
})

test_that("form_edit() maps each input to its edit", {
  dag <- small_dag()
  run <- function(...) form_edit(dag, ...)()
  expect_identical(run("exposure", "n4")$exposure, "n4")
  expect_identical(run("adjusted", c("n2", "n4"))$adjusted, c("n2", "n4"))
  expect_identical(run("arrow", "hooks")$arrow, "hooks")
  expect_identical(run("padding", 3)$padding, 3)
  expect_identical(run("node_label", "$E$", "node:n1")$nodes$n1$label, "$E$")
  # an emptied label goes back to following the name
  labeled <- dag_style_node(dag, "n1", label = "$E$")
  expect_identical(form_edit(labeled, "node_label", NULL, "node:n1")()$nodes$n1$label, "")
  expect_identical(run("edge_lwd", "thick", "edge:n4_n3")$edges$n4_n3$lwd, "thick")
  expect_null(form_edit(dag, "edge_lwd", "thick", "edge:n1_n9"))
  expect_null(form_edit(dag, "font", NULL))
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
    form(session, "arrow", "hooks")
    form(session, "font", "serif")
    form(session, "padding", 6)
    expect_identical(dag()[c("arrow", "font", "padding")], list(arrow = "hooks", font = "serif", padding = 6))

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
  expect_match(html(dag, simpleError("boom")), "could not analyze", fixed = TRUE)
})

test_that("run_app() returns an app whose UI builds", {
  app <- run_app(pdf = FALSE)
  expect_s3_class(app, "shiny.appobj")
  ui <- as.character(app_ui(pdf = TRUE)(NULL))
  expect_match(ui, 'id="pad"', fixed = TRUE)
  expect_match(ui, 'id="preview_pdf"', fixed = TRUE)
  expect_no_match(as.character(app_ui(pdf = FALSE)(NULL)), 'id="preview_pdf"', fixed = TRUE)
})
