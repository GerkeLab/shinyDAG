# Converts the four example DAGs that shipped with shinyDAG 1.0 (saved Shiny
# bookmark states, kept in data-raw/v1-examples/) to the JSON format of 2.0.
# Run from the package root after devtools::load_all().

meta <- list(
  "classic-confounding" = list(
    title = "Classic Confounding",
    description = "This depicts <em>classic confounding</em>, where a confounder C is a common cause of exposure (E) and outcome (Y)."
  ),
  "differential-loss-to-follow-up" = list(
    title = "Differential Loss to Follow-Up",
    description = "This depicts <em>differential loss to follow up</em>, where patients may be censored (C) depending on their value of L."
  ),
  "mediator-with-confounding" = list(
    title = "Mediator with Confounding",
    description = "This shows a <em>mediator with confounding</em>, where the variable M mediates the effect of E on Y, which is confounded by the variable C."
  ),
  "selection-bias" = list(
    title = "Selection Bias",
    description = "This depicts classic <em>selection bias</em>, where C denotes criteria under which the data are observed which, in turn, is a downstream consequence of exposure (E) and outcome (D)."
  )
)

# xcolor's svgnames are capitalised; 1.0 stored some colours in lower case.
fix_color <- function(x, default) {
  if (is.null(x) || !nzchar(x)) return(default)
  hit <- match(tolower(x), tolower(xcolors$color))
  if (is.na(hit)) default else xcolors$color[[hit]]
}

for (slug in names(meta)) {
  v1 <- as.list(readRDS(file.path("data-raw", "v1-examples", paste0(slug, ".rds"))))
  old_nodes <- Filter(function(n) isTRUE(n$x > 0), v1$rvn$nodes)
  ids <- stats::setNames(paste0("n", seq_along(old_nodes)), names(old_nodes))

  dag <- dag_new()
  for (hash in names(old_nodes)) {
    n <- old_nodes[[hash]]
    dag$nodes[[ids[[hash]]]] <- node_default(n$name, n$x, n$y)
    dag <- dag_style_node(
      dag, ids[[hash]],
      color_text = fix_color(n$color_text, "Black"),
      color_fill = fix_color(n$color_fill, "White"),
      color_draw = fix_color(n$color_draw, "Black")
    )
  }
  for (e in v1$rve$edges) {
    dag <- dag_toggle_edge(dag, ids[[e$from]], ids[[e$to]])
    dag <- dag_style_edge(
      dag, edge_key(ids[[e$from]], ids[[e$to]]),
      angle = e$angle %||% 0L,
      color = fix_color(e$color, "Black"),
      lty = e$lty %||% "solid",
      lwd = e$lineT %||% "thin"
    )
  }
  role <- function(x) unname(ids[intersect(x %||% character(), names(ids))])
  dag <- dag_set_exposure(dag, role(v1$sel$exposureNode))
  dag <- dag_set_outcome(dag, role(v1$sel$outcomeNode))
  dag <- dag_set_adjusted(dag, role(v1$sel$adjustNode))

  writeLines(
    dag_to_json(dag, title = meta[[slug]]$title, description = meta[[slug]]$description),
    file.path("inst", "examples", paste0(slug, ".json"))
  )
}

# Thumbnails for the Examples page, typeset with the local LaTeX installation
# and converted to SVG with poppler's pdftocairo.
dir.create(file.path("inst", "www", "examples"), showWarnings = FALSE, recursive = TRUE)
for (slug in names(meta)) {
  dag <- load_examples(file.path("inst", "examples"))[[slug]]$dag
  pdf <- tempfile(fileext = ".pdf")
  compile_pdf(tikz_document(dag_tikz(dag), dag$font, padding = 2), pdf)
  svg <- file.path("inst", "www", "examples", paste0(slug, ".svg"))
  status <- system2("pdftocairo", c("-svg", shQuote(pdf), shQuote(svg)))
  stopifnot(status == 0)
}
