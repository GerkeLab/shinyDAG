# The browser TeX engine is fetched at run time from pinned CDN URLs rather
# than shipped in the package: its DVI-to-SVG converter is GPL-3 and this
# package is MIT. See decisions/ for the reasoning.
engine_config <- function() {
  base <- "https://cdn.jsdelivr.net/npm/isomorphic-tikzjax@0.1.1"
  list(
    entry = paste0(base, "/+esm"),
    tex = paste0(base, "/tex"),
    fonts = paste0(base, "/css/bakoma/ttf")
  )
}

app_dependencies <- function() {
  htmltools::htmlDependency(
    name = "shinydag",
    version = as.character(utils::packageVersion("shinyDAG")),
    src = c(href = "shinydag"),
    script = c("lib/opentype.min.js", "tikz.js", "pad.js", "app.js")
  )
}

# Sketch pad output. Send it `pad_state()`; what the user does on the pad
# arrives as `input$<id>_event`. `mode_input` names a radio input with values
# "move" and "connect"; the pad reads it in the browser, so switching modes
# takes effect at once instead of after a round trip to R.
dag_pad_output <- function(id, mode_input = NULL) {
  htmltools::tagList(
    app_dependencies(),
    htmltools::div(
      id = id,
      class = "shinydag-pad",
      `data-mode-input` = mode_input,
      tabindex = "0",
      role = "application",
      `aria-label` = "DAG sketch pad"
    )
  )
}

render_dag_pad <- function(expr, env = parent.frame(), quoted = FALSE) {
  func <- shiny::installExprFunction(expr, "func", env, quoted)
  shiny::createRenderFunction(func, function(value, session, name, ...) value, dag_pad_output)
}

# TikZ preview output. Send it `tikz_spec()`; the picture is compiled in the
# browser, so this works without LaTeX on the machine running R.
tikz_output <- function(id, placeholder = "") {
  engine <- engine_config()
  htmltools::tagList(
    app_dependencies(),
    htmltools::div(
      id = id,
      class = "shinydag-tikz",
      `data-worker` = "shinydag/engine-worker.js",
      `data-engine-entry` = engine$entry,
      `data-engine-tex` = engine$tex,
      `data-engine-fonts` = engine$fonts,
      `data-placeholder` = placeholder,
      `aria-live` = "polite"
    )
  )
}

render_tikz <- function(expr, env = parent.frame(), quoted = FALSE) {
  func <- shiny::installExprFunction(expr, "func", env, quoted)
  shiny::createRenderFunction(func, function(value, session, name, ...) value, tikz_output)
}

tikz_spec <- function(tikz, font = "sans", padding = 0) {
  list(
    tikz = tikz,
    libraries = paste(tikz_libraries, collapse = ","),
    preamble = tikz_preamble(font) %||% "",
    padding = padding
  )
}

# What the pad needs to draw the DAG.
pad_state <- function(dag, selected = NULL, edit = NULL) {
  nodes <- Map(function(id, node) {
    list(
      id = id,
      name = node$name,
      x = node$x,
      y = node$y,
      role = if (id %in% dag$exposure) "exposure" else if (id %in% dag$outcome) "outcome" else "",
      adjusted = id %in% dag$adjusted
    )
  }, names(dag$nodes), dag$nodes)
  edges <- Map(function(key, edge) {
    list(
      key = key,
      from = edge$from,
      to = edge$to,
      angle = edge$angle,
      color = xcolors$hex[[match(edge$color, xcolors$color)]],
      lty = edge$lty,
      lwd = edge$lwd
    )
  }, names(dag$edges), dag$edges)
  list(
    cols = grid_cols,
    rows = grid_rows,
    nodes = unname(nodes),
    edges = unname(edges),
    selected = selected,
    edit = edit
  )
}

# Colour picker over the xcolor svgnames, each option shown in its own colour.
color_input <- function(id, label, selected = "Black") {
  choices <- stats::setNames(
    xcolors$color,
    sprintf("background-color:%s;color:%s", xcolors$hex, xcolors$text)
  )
  shiny::selectizeInput(
    id, label,
    choices = choices,
    selected = selected,
    options = list(
      searchField = "value",
      render = I(
        "{
          item: (item, escape) =>
            `<div><span class=\"shinydag-swatch\" style=\"${item.label}\"></span>${escape(item.value)}</div>`,
          option: (item, escape) =>
            `<div style=\"${item.label};padding:.35em .75em\">${escape(item.value)}</div>`
        }"
      )
    )
  )
}

# Radio buttons drawn as a Bootstrap button group. The markup carries the
# classes Shiny's own radio binding looks for, so it reads as `input$<id>`.
segmented_input <- function(id, choices, selected = choices[[1]]) {
  buttons <- Map(function(value, label) {
    button_id <- paste0(id, "-", value)
    htmltools::tagList(
      htmltools::tags$input(
        type = "radio", class = "btn-check", name = id, id = button_id,
        value = value, autocomplete = "off",
        checked = if (identical(value, selected)) NA
      ),
      htmltools::tags$label(class = "btn btn-outline-secondary btn-sm", `for` = button_id, label)
    )
  }, unname(choices), names(choices))
  htmltools::div(
    id = id,
    class = "shiny-input-radiogroup btn-group",
    role = "radiogroup",
    buttons
  )
}
