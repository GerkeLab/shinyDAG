app_theme <- function() {
  rules <- readLines(system.file("www", "shinydag.scss", package = "shinyDAG"), warn = FALSE)
  bslib::bs_add_rules(
    bslib::bs_theme(version = 5, primary = "#418c7a"),
    paste(rules, collapse = "\n")
  )
}

app_ui <- function(pdf = FALSE) {
  examples <- load_examples()
  function(request) {
    bslib::page_navbar(
      title = "shinyDAG",
      id = "page",
      theme = app_theme(),
      window_title = "shinyDAG",
      fillable = FALSE,
      padding = "1rem",
      navbar_options = bslib::navbar_options(underline = TRUE),
      bslib::nav_panel("Build", value = "build", build_panel(pdf)),
      bslib::nav_panel("LaTeX", value = "latex", latex_panel(pdf)),
      bslib::nav_panel("Examples", value = "examples", examples_panel(examples)),
      bslib::nav_panel("About", value = "about", about_panel()),
      bslib::nav_spacer(),
      bslib::nav_menu(
        "File",
        align = "right",
        bslib::nav_item(shiny::actionLink("new_dag", "New DAG", class = "dropdown-item")),
        bslib::nav_item(shiny::actionLink("open_dag", "Open\u2026", class = "dropdown-item")),
        bslib::nav_item(shiny::downloadLink("save_dag", "Save", class = "dropdown-item"))
      ),
      bslib::nav_item(
        htmltools::tags$a(
          href = "https://github.com/GerkeLab/shinyDAG",
          target = "_blank",
          rel = "noopener",
          `aria-label` = "shinyDAG on GitHub",
          shiny::icon("github")
        )
      )
    )
  }
}

# ---- Build ----------------------------------------------------------------

build_panel <- function(pdf) {
  bslib::layout_columns(
    col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5, 7, 5)),
    sketch_card(),
    preview_card(
      "preview", "Preview", pdf, "Your DAG appears here as you sketch it.",
      extras = htmltools::tags$li(
        shiny::downloadLink("download_r", "R code (dagitty and ggdag)", class = "dropdown-item")
      )
    ),
    question_card(),
    style_card()
  )
}

sketch_card <- function() {
  toolbar_button <- function(id, label, icon, class = "btn-outline-secondary") {
    shiny::actionButton(
      id, NULL,
      icon = shiny::icon(icon), class = paste("btn-sm", class),
      title = label, `aria-label` = label
    )
  }
  bslib::card(
    bslib::card_header(
      class = "d-flex flex-wrap align-items-center gap-2",
      htmltools::span("Sketch", class = "me-auto"),
      segmented_input("pad_mode", c("Move" = "move", "Draw arrows" = "connect")),
      shiny::actionButton("add_node", "Add node", icon = shiny::icon("plus"), class = "btn-sm btn-primary"),
      htmltools::div(
        class = "btn-group",
        toolbar_button("undo", "Undo", "rotate-left"),
        toolbar_button("redo", "Redo", "rotate-right")
      ),
      toolbar_button("delete", "Delete the selected node or arrow", "trash-can", "btn-outline-danger")
    ),
    bslib::card_body(
      dag_pad_output("pad", mode_input = "pad_mode"),
      shiny::conditionalPanel(
        "input.pad_mode != 'connect'",
        shiny::helpText(
          "Drag nodes to arrange them. Double-click the grid to add a node,",
          "or a node to rename it."
        )
      ),
      shiny::conditionalPanel(
        "input.pad_mode == 'connect'",
        shiny::helpText(
          "Drag from one node to another to draw an arrow. Draw it again to",
          "remove it, or the other way round to flip it."
        )
      ),
      htmltools::div(
        class = "shinydag-legend",
        htmltools::span(htmltools::span(class = "chip exposure"), "Exposure"),
        htmltools::span(htmltools::span(class = "chip outcome"), "Outcome"),
        htmltools::span(htmltools::span(class = "chip adjusted"), "Adjusted"),
        htmltools::span(htmltools::span(class = "chip selected"), "Selected")
      )
    )
  )
}

export_item <- function(target, format, label) {
  htmltools::tags$li(htmltools::tags$a(
    class = "dropdown-item disabled", href = "#", role = "button",
    `data-shinydag-export` = format, `data-target` = target, label
  ))
}

download_menu <- function(target, pdf, extras = NULL) {
  htmltools::div(
    class = "dropdown",
    htmltools::tags$button(
      class = "btn btn-sm btn-primary dropdown-toggle", type = "button",
      `data-bs-toggle` = "dropdown", `aria-expanded` = "false",
      shiny::icon("download"), "Download"
    ),
    htmltools::tags$ul(
      class = "dropdown-menu dropdown-menu-end",
      export_item(target, "svg", "SVG, vector image"),
      export_item(target, "png", "PNG, 600 dpi"),
      if (pdf) {
        htmltools::tags$li(shiny::downloadLink(paste0(target, "_pdf"), "PDF", class = "dropdown-item"))
      },
      htmltools::tags$li(htmltools::tags$hr(class = "dropdown-divider")),
      htmltools::tags$li(
        shiny::downloadLink(paste0(target, "_tex"), "LaTeX source (.tex)", class = "dropdown-item")
      ),
      extras
    )
  )
}

preview_card <- function(id, title, pdf, placeholder, extras = NULL) {
  bslib::card(
    full_screen = TRUE,
    bslib::card_header(
      class = "d-flex align-items-center",
      htmltools::span(title, class = "me-auto"),
      download_menu(id, pdf, extras)
    ),
    bslib::card_body(tikz_output(id, placeholder))
  )
}

question_card <- function() {
  bslib::card(
    bslib::card_header("Exposure, outcome and adjustment"),
    bslib::card_body(
      # Otherwise the inputs stretch to fill the card and push the results down.
      fillable = FALSE,
      bslib::layout_columns(
        class = "shinydag-mirror",
        col_widths = bslib::breakpoints(sm = 12, md = c(4, 4, 4)),
        shiny::selectInput("exposure", "Exposure", choices = c("None" = "")),
        shiny::selectInput("outcome", "Outcome", choices = c("None" = "")),
        shiny::selectizeInput(
          "adjusted", "Adjust for",
          choices = NULL, multiple = TRUE, options = list(placeholder = "Nothing")
        )
      ),
      shiny::uiOutput("diagnostics")
    )
  )
}

style_card <- function() {
  bslib::card(
    bslib::card_header("Style"),
    bslib::card_body(
      fillable = FALSE,
      # The inputs in .shinydag-mirror show DAG state. See app.js for how
      # their changes reach R as `input$edit`.
      class = "shinydag-mirror",
      htmltools::div(
        class = "shinydag-inspector",
        # Names the node or arrow the inputs below are showing.
        htmltools::div(class = "d-none", shiny::textInput("inspector_item", NULL)),
        bslib::navset_hidden(
          id = "inspector",
          bslib::nav_panel_hidden(
            "none",
            shiny::helpText("Select a node or an arrow on the sketch to change how it looks.")
          ),
          bslib::nav_panel_hidden(
            "node",
            bslib::layout_columns(
              col_widths = bslib::breakpoints(sm = 12, md = c(6, 6, 12, 4, 4, 4)),
              shiny::textInput("node_name", "Name", updateOn = "blur"),
              shiny::textInput("node_label", "LaTeX label", updateOn = "blur"),
              shiny::helpText(
                "The label is what the figure shows. It follows the name unless",
                "you write LaTeX here, such as", htmltools::tags$code("$X_1$", .noWS = "after"), "."
              ),
              color_input("node_text", "Text", "Black"),
              color_input("node_fill", "Fill", "White"),
              color_input("node_draw", "Border", "Black")
            ),
            shiny::helpText("The border is drawn on nodes you adjust for.")
          ),
          bslib::nav_panel_hidden(
            "edge",
            htmltools::tags$p(
              class = "fw-semibold mb-2",
              shiny::textOutput("edge_title", inline = TRUE)
            ),
            shiny::sliderInput(
              "edge_angle", "Bend",
              min = -180, max = 180, value = 0, step = 15, width = "100%"
            ),
            bslib::layout_columns(
              col_widths = bslib::breakpoints(sm = 12, md = c(4, 4, 4)),
              color_input("edge_color", "Colour", "Black"),
              shiny::selectInput("edge_lty", "Line", choices = line_types),
              shiny::selectInput("edge_lwd", "Thickness", choices = line_widths, selected = "thin")
            )
          )
        )
      ),
      htmltools::tags$hr(class = "my-1"),
      htmltools::tags$h3("Whole figure", class = "h6 mb-0"),
      bslib::layout_columns(
        col_widths = bslib::breakpoints(sm = 12, md = c(4, 4, 4)),
        shiny::selectInput("arrow", "Arrowhead", choices = arrow_tips),
        shiny::selectInput("font", "Font", choices = c("Sans serif" = "sans", "Serif" = "serif")),
        shiny::numericInput("padding", "Padding (pt)", value = 0, min = 0, max = 500, updateOn = "blur")
      )
    )
  )
}

# ---- LaTeX ----------------------------------------------------------------

latex_panel <- function(pdf) {
  bslib::layout_columns(
    col_widths = bslib::breakpoints(sm = 12, lg = c(6, 6)),
    bslib::card(
      bslib::card_header(
        class = "d-flex align-items-center gap-2",
        htmltools::span("TikZ code", class = "me-auto"),
        htmltools::tags$button(
          class = "btn btn-sm btn-outline-secondary", type = "button",
          `data-shinydag-copy` = "tex_manual", "Copy"
        ),
        shiny::actionButton("tex_reset", "Reset", class = "btn-sm btn-outline-secondary")
      ),
      bslib::card_body(
        class = "shinydag-code",
        shiny::helpText(
          "Edit the TikZ that shinyDAG wrote. Edits change this preview and its",
          "downloads only. They don't feed back into the sketch, and changing",
          "the DAG on the Build page replaces them."
        ),
        shiny::textAreaInput("tex_manual", NULL, rows = 20, width = "100%")
      )
    ),
    preview_card("tex_preview", "Preview", pdf, "Sketch a DAG on the Build page to get its TikZ here.")
  )
}

# ---- Examples -------------------------------------------------------------

examples_panel <- function(examples) {
  cards <- Map(function(slug, example) {
    thumbnail <- file.path("examples", paste0(slug, ".svg"))
    has_thumbnail <- file.exists(system.file("www", thumbnail, package = "shinyDAG"))
    bslib::card(
      bslib::card_header(example$title),
      bslib::card_body(
        if (has_thumbnail) {
          htmltools::tags$img(
            src = paste0("shinydag/", thumbnail), alt = paste("Diagram:", example$title),
            class = "d-block mx-auto mb-3",
            style = "width: 100%; height: 120px; object-fit: contain;"
          )
        },
        htmltools::tags$p(htmltools::HTML(example$description))
      ),
      bslib::card_footer(
        shiny::actionButton(paste0("example_", slug), "Load this example", class = "btn-sm btn-primary")
      )
    )
  }, names(examples), examples)
  do.call(
    bslib::layout_column_wrap,
    c(list(width = "320px", heights_equal = "row"), unname(cards))
  )
}

# ---- About ----------------------------------------------------------------

about_panel <- function() {
  link <- function(href, ...) htmltools::tags$a(href = href, target = "_blank", rel = "noopener", ...)
  bslib::layout_columns(
    col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
    bslib::card(
      bslib::card_header("About shinyDAG"),
      bslib::card_body(
        htmltools::tags$p(
          "shinyDAG draws directed acyclic graphs (DAGs) as publication-quality",
          "TikZ figures, and uses", link("https://www.dagitty.net", "dagitty"),
          "to list adjustment sets and the paths that are open between an",
          "exposure and an outcome."
        ),
        htmltools::tags$p(
          "The figure is typeset by a TeX engine that runs in your browser, so",
          "you don't need LaTeX installed. Your work is kept in this browser",
          "between visits; use", htmltools::tags$strong("File > Save"),
          "to keep a copy or share one."
        ),
        htmltools::tags$h3("Citing shinyDAG", class = "h6 mt-3"),
        htmltools::tags$p(
          "Jordan Creed, Garrick Aden-Buie and Travis Gerke. shinyDAG.",
          link("https://doi.org/10.5281/zenodo.1288712", "doi:10.5281/zenodo.1288712")
        ),
        htmltools::tags$p(
          class = "text-body-secondary small mb-0",
          paste("Version", utils::packageVersion("shinyDAG"))
        )
      )
    ),
    bslib::card(
      bslib::card_header("Development team"),
      bslib::card_body(
        htmltools::tags$ul(
          htmltools::tags$li("Jordan Creed"),
          htmltools::tags$li(link("https://www.garrickadenbuie.com", "Garrick Aden-Buie")),
          htmltools::tags$li(link("https://travisgerke.com", "Travis Gerke"))
        ),
        htmltools::tags$p(
          "The code is on GitHub at",
          link("https://github.com/GerkeLab/shinyDAG", "GerkeLab/shinyDAG", .noWS = "after"),
          ". Questions, bug reports and ideas are welcome as",
          link("https://github.com/GerkeLab/shinyDAG/issues", "issues", .noWS = "after"),
          "."
        ),
        link(
          "https://www.gerkelab.com",
          htmltools::tags$img(src = "shinydag/gerkelab.png", alt = "GerkeLab", height = "72")
        )
      )
    )
  )
}
