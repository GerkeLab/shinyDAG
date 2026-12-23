history_limit <- 100L

app_server <- function(pdf = FALSE) {
  examples <- load_examples()

  function(input, output, session) {
    # ---- State ------------------------------------------------------------
    # The DAG is whatever the undo history points at, so every change is one
    # more entry in the stack and undo is a step back.
    history <- shiny::reactiveValues(stack = list(dag_new()), at = 1L)
    dag <- shiny::reactive(history$stack[[history$at]])
    selected <- shiny::reactiveVal(NULL)
    edit_request <- shiny::reactiveVal(NULL)
    edit_count <- 0L
    resync <- shiny::reactiveVal(0L)
    autosave_ready <- shiny::reactiveVal(FALSE)
    # The item whose values the Style inputs currently show. Edits apply to
    # it, not to the selection, which may already have moved on.
    inspected <- NULL

    commit <- function(new) {
      shiny::isolate({
        if (identical(new, dag())) {
          return(FALSE)
        }
        stack <- c(history$stack[seq_len(history$at)], list(new))
        history$stack <- utils::tail(stack, history_limit)
        history$at <- length(history$stack)
        TRUE
      })
    }

    # Refills the Style inputs from the DAG, for when what was typed is not
    # what was stored (a refused edit, a trimmed name, an emptied field).
    put_back <- function() shiny::isolate(resync(resync() + 1L))

    # Applies an edit. A refused edit is reported; TRUE means it was accepted.
    edit <- function(new) {
      tryCatch(
        {
          if (!commit(new)) put_back()
          TRUE
        },
        shinydag_error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "warning")
          put_back()
          FALSE
        }
      )
    }

    selection <- shiny::reactive({
      item <- selected()
      if (is.null(item)) {
        return(NULL)
      }
      known <- if (item$type == "node") names(dag()$nodes) else names(dag()$edges)
      if (item$id %in% known) item
    })

    # ---- Sketch pad -------------------------------------------------------
    add_node <- function(x, y) {
      id <- next_node_id(dag())
      if (edit(dag_add_node(dag(), x, y))) {
        selected(list(type = "node", id = id))
        edit_count <<- edit_count + 1L
        edit_request(list(id = id, n = edit_count))
      }
    }

    delete_selection <- function() {
      item <- selection()
      if (is.null(item)) {
        return()
      }
      edit(
        if (item$type == "node") {
          dag_delete_node(dag(), item$id)
        } else {
          dag_delete_edge(dag(), item$id)
        }
      )
      selected(NULL)
    }

    undo <- function() {
      if (history$at > 1L) history$at <- history$at - 1L
    }
    redo <- function() {
      if (history$at < length(history$stack)) history$at <- history$at + 1L
    }

    shiny::observeEvent(input$pad_event, {
      event <- input$pad_event
      switch(
        event$type %||% "",
        add = add_node(event$x, event$y),
        move = edit(dag_move_node(dag(), event$id, event$x, event$y)),
        connect = if (edit(dag_toggle_edge(dag(), event$from, event$to))) {
          selected(list(type = "node", id = event$from))
        },
        rename = edit(dag_rename_node(dag(), event$id, event$name)),
        select = selected(
          if (isTRUE(event$kind %in% c("node", "edge"))) list(type = event$kind, id = event$id)
        ),
        delete = delete_selection(),
        undo = undo(),
        redo = redo()
      )
    })

    shiny::observeEvent(input$add_node, {
      cell <- tryCatch(
        next_free_cell(dag()),
        shinydag_error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "warning")
          NULL
        }
      )
      if (!is.null(cell)) add_node(cell[["x"]], cell[["y"]])
    })
    shiny::observeEvent(input$delete, delete_selection())
    shiny::observeEvent(input$undo, undo())
    shiny::observeEvent(input$redo, redo())

    shiny::observe({
      shiny::updateActionButton(session, "undo", disabled = history$at <= 1L)
      shiny::updateActionButton(session, "redo", disabled = history$at >= length(history$stack))
      shiny::updateActionButton(session, "delete", disabled = is.null(selection()))
    })

    output$pad <- render_dag_pad(pad_state(dag(), selection(), edit_request()))

    # ---- Exposure, outcome, adjustment ------------------------------------
    shiny::observe({
      d <- dag()
      nodes <- node_choices(d)
      one <- function(id) if (length(id)) id else ""
      shiny::updateSelectInput(session, "exposure", choices = c("None" = "", nodes), selected = one(d$exposure))
      shiny::updateSelectInput(session, "outcome", choices = c("None" = "", nodes), selected = one(d$outcome))
      shiny::updateSelectizeInput(session, "adjusted", choices = nodes, selected = d$adjusted)
    })

    shiny::observeEvent(input$exposure, edit(dag_set_exposure(dag(), input$exposure)), ignoreInit = TRUE)
    shiny::observeEvent(input$outcome, edit(dag_set_outcome(dag(), input$outcome)), ignoreInit = TRUE)
    shiny::observeEvent(
      input$adjusted,
      edit(dag_set_adjusted(dag(), input$adjusted)),
      ignoreNULL = FALSE, ignoreInit = TRUE
    )

    # Styling a node or an arrow doesn't change the causal structure, so the
    # dagitty results are cached on the structure alone.
    diagnostics <- shiny::bindCache(
      shiny::reactive(tryCatch(dag_diagnostics(dag()), error = function(e) e)),
      dag_structure(dag())
    )
    output$diagnostics <- shiny::renderUI(diagnostics_ui(dag(), diagnostics()))

    # ---- Style ------------------------------------------------------------
    # Runs after the edit observers below, so a value typed for one item is
    # applied before the inputs are refilled for the next.
    shiny::observe(priority = -10, {
      resync()
      item <- selection()
      d <- dag()
      inspected <<- item
      if (is.null(item)) {
        bslib::nav_select("inspector", "none")
      } else if (item$type == "node") {
        node <- d$nodes[[item$id]]
        shiny::updateTextInput(session, "node_name", value = node$name)
        shiny::updateTextInput(session, "node_label", value = node_latex(node))
        shiny::updateSelectizeInput(session, "node_text", selected = node$color_text)
        shiny::updateSelectizeInput(session, "node_fill", selected = node$color_fill)
        shiny::updateSelectizeInput(session, "node_draw", selected = node$color_draw)
        bslib::nav_select("inspector", "node")
      } else {
        edge <- d$edges[[item$id]]
        shiny::updateSliderInput(session, "edge_angle", value = edge$angle)
        shiny::updateSelectizeInput(session, "edge_color", selected = edge$color)
        shiny::updateSelectInput(session, "edge_lty", selected = edge$lty)
        shiny::updateSelectInput(session, "edge_lwd", selected = edge$lwd)
        bslib::nav_select("inspector", "edge")
      }
    })

    inspected_id <- function(type) {
      item <- inspected
      known <- if (type == "node") names(dag()$nodes) else names(dag()$edges)
      shiny::req(!is.null(item), item$type == type, item$id %in% known)
      item$id
    }

    # One observer per input: the browser reports some inputs later than
    # others, and a shared observer would apply stale values of the rest.
    style_input <- function(id, type, apply, required = TRUE) {
      shiny::observeEvent(input[[id]], priority = 10, ignoreInit = TRUE, {
        value <- input[[id]]
        if (required && (length(value) != 1 || is.na(value) || !nzchar(value))) {
          put_back()
          return()
        }
        edit(apply(dag(), inspected_id(type), value))
      })
    }
    style_input("node_name", "node", function(d, id, v) dag_rename_node(d, id, v), required = FALSE)
    style_input("node_label", "node", function(d, id, v) dag_style_node(d, id, label = v), required = FALSE)
    style_input("node_text", "node", function(d, id, v) dag_style_node(d, id, color_text = v))
    style_input("node_fill", "node", function(d, id, v) dag_style_node(d, id, color_fill = v))
    style_input("node_draw", "node", function(d, id, v) dag_style_node(d, id, color_draw = v))
    style_input("edge_angle", "edge", function(d, id, v) dag_style_edge(d, id, angle = v))
    style_input("edge_color", "edge", function(d, id, v) dag_style_edge(d, id, color = v))
    style_input("edge_lty", "edge", function(d, id, v) dag_style_edge(d, id, lty = v))
    style_input("edge_lwd", "edge", function(d, id, v) dag_style_edge(d, id, lwd = v))

    output$edge_title <- shiny::renderText({
      item <- selection()
      shiny::req(item, item$type == "edge")
      edge <- dag()$edges[[item$id]]
      paste(dag()$nodes[[edge$from]]$name, "\u2192", dag()$nodes[[edge$to]]$name)
    })

    shiny::observe({
      resync()
      d <- dag()
      shiny::updateSelectInput(session, "arrow", selected = d$arrow)
      shiny::updateSelectInput(session, "font", selected = d$font)
      shiny::updateNumericInput(session, "padding", value = d$padding)
    })
    shiny::observeEvent(input$arrow, edit(dag_set_options(dag(), arrow = input$arrow)), ignoreInit = TRUE)
    shiny::observeEvent(input$font, edit(dag_set_options(dag(), font = input$font)), ignoreInit = TRUE)
    shiny::observeEvent(input$padding, ignoreInit = TRUE, {
      if (is.na(input$padding)) put_back() else edit(dag_set_options(dag(), padding = input$padding))
    })

    # ---- Preview and LaTeX ------------------------------------------------
    preview <- shiny::debounce(
      shiny::reactive(tikz_spec(dag_tikz(dag()), dag()$font, dag()$padding)),
      250
    )
    output$preview <- render_tikz(preview())

    shiny::observe(shiny::updateTextAreaInput(session, "tex_manual", value = dag_tikz(dag())))
    shiny::observeEvent(input$tex_reset, {
      shiny::updateTextAreaInput(session, "tex_manual", value = dag_tikz(dag()))
    })
    tex_manual <- shiny::debounce(shiny::reactive(input$tex_manual %||% ""), 700)
    output$tex_preview <- render_tikz(tikz_spec(tex_manual(), dag()$font, dag()$padding))

    # ---- Downloads --------------------------------------------------------
    document <- function(tikz) tikz_document(tikz, dag()$font, dag()$padding)

    # The links live in menus that start out closed, and Shiny leaves a hidden
    # download link without its URL unless told not to wait.
    add_download <- function(id, filename, write) {
      output[[id]] <- shiny::downloadHandler(filename, write)
      shiny::outputOptions(output, id, suspendWhenHidden = FALSE)
    }
    add_text_download <- function(id, filename, content) {
      add_download(id, filename, function(file) write_utf8(content(), file))
    }
    add_text_download("preview_tex", "DAG.tex", function() document(dag_tikz(dag())))
    add_text_download("tex_preview_tex", "DAG.tex", function() document(input$tex_manual %||% ""))
    add_text_download("download_r", "DAG.R", function() dag_r_code(dag()))
    add_text_download("save_dag", "DAG.json", function() dag_to_json(dag()))

    if (pdf) {
      add_pdf_download <- function(id, tikz) {
        add_download(id, "DAG.pdf", function(file) {
          tryCatch(
            compile_pdf(document(tikz()), file),
            error = function(e) {
              shiny::showNotification("LaTeX could not compile the PDF.", type = "error")
              stop(e)
            }
          )
        })
      }
      add_pdf_download("preview_pdf", function() dag_tikz(dag()))
      add_pdf_download("tex_preview_pdf", function() input$tex_manual %||% "")
    }

    # ---- Files, examples, autosave ----------------------------------------
    shiny::observeEvent(input$new_dag, {
      commit(dag_new())
      selected(NULL)
      bslib::nav_select("page", "build")
    })

    shiny::observeEvent(input$open_dag, {
      shiny::showModal(shiny::modalDialog(
        title = "Open a DAG",
        shiny::fileInput("open_file", "A .json file saved from shinyDAG", accept = ".json", width = "100%"),
        easyClose = TRUE,
        footer = shiny::modalButton("Cancel")
      ))
    })
    shiny::observeEvent(input$open_file, {
      text <- paste(readLines(input$open_file$datapath, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
      if (edit(dag_from_json(text))) {
        selected(NULL)
        shiny::removeModal()
        bslib::nav_select("page", "build")
      }
    })

    lapply(names(examples), function(slug) {
      shiny::observeEvent(input[[paste0("example_", slug)]], {
        commit(examples[[slug]]$dag)
        selected(NULL)
        bslib::nav_select("page", "build")
      })
    })

    # The browser reports its saved DAG once, right after connecting. Saving
    # waits for that, or the empty starting DAG would overwrite it first.
    shiny::observeEvent(input$autosave, once = TRUE, {
      saved <- tryCatch(dag_from_json(input$autosave), error = function(e) NULL)
      if (!is.null(saved) && length(saved$nodes) && !length(dag()$nodes)) {
        history$stack <- list(saved)
        history$at <- 1L
        shiny::showNotification(
          "Picked up where you left off. Use File > New DAG to start over.",
          duration = 6
        )
      }
      autosave_ready(TRUE)
    })
    shiny::observe({
      shiny::req(autosave_ready())
      session$sendCustomMessage("shinydag-autosave", as.character(dag_to_json(dag())))
    })
  }
}

# The parts of a DAG that decide its adjustment sets and paths.
dag_structure <- function(dag) {
  list(
    names = node_names(dag),
    edges = names(dag$edges),
    exposure = dag$exposure,
    outcome = dag$outcome,
    adjusted = dag$adjusted
  )
}

diagnostics_ui <- function(dag, result) {
  if (!length(dag$edges)) {
    return(NULL)
  }
  if (is.null(result)) {
    return(shiny::helpText(
      "Choose an exposure and an outcome to see adjustment sets and the paths",
      "that are open between them."
    ))
  }
  if (inherits(result, "error")) {
    return(htmltools::div(
      class = "alert alert-warning mb-0",
      "dagitty could not analyse this DAG:", conditionMessage(result)
    ))
  }

  code_list <- function(x) lapply(x, function(item) htmltools::div(htmltools::tags$code(item)))
  sets <- result$adjustment_sets
  set_text <- vapply(sets, function(s) paste0("{", paste(s, collapse = ", "), "}"), character(1))
  sets_ui <- if (!length(sets)) {
    if (length(dag$adjusted)) {
      "No valid adjustment set contains everything you adjusted for."
    } else {
      "No valid adjustment set exists for this DAG."
    }
  } else if (any(lengths(sets) == 0)) {
    "No adjustment is needed."
  } else {
    code_list(set_text)
  }

  htmltools::tags$dl(
    class = "shinydag-diagnostics mb-0",
    htmltools::tags$dt(
      "Minimal sufficient adjustment sets",
      if (length(dag$adjusted)) {
        htmltools::span(class = "fw-normal text-body-secondary", "that include the nodes you adjusted for")
      }
    ),
    htmltools::tags$dd(sets_ui),
    htmltools::tags$dt("Open causal paths"),
    htmltools::tags$dd(
      if (length(result$open_causal)) code_list(result$open_causal) else "None."
    ),
    htmltools::tags$dt("Open non-causal paths"),
    htmltools::tags$dd(
      if (length(result$open_noncausal)) code_list(result$open_noncausal) else "None."
    )
  )
}
