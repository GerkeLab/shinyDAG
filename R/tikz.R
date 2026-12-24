tikz_libraries <- c("matrix", "arrows", "decorations.pathmorphing")

node_latex <- function(node) {
  if (nzchar(node$label)) node$label else escape_latex(node$name)
}

# Plain black-on-white nodes need no style, which keeps the TikZ short.
node_tikz_style <- function(node, adjusted) {
  if (!adjusted && node$color_fill == "White" && node$color_text == "Black") {
    return(NA_character_)
  }
  paste(
    c(
      if (adjusted) paste0("draw=", node$color_draw),
      paste0("fill=", node$color_fill),
      paste0("text=", node$color_text)
    ),
    collapse = ", "
  )
}

# TikZ for the DAG: nodes in a `matrix of nodes`, one cell per grid position
# between the outermost nodes, and edges that refer to cells as (m-row-col).
dag_tikz <- function(dag) {
  nodes <- dag$nodes
  if (!length(nodes)) {
    return("")
  }
  ids <- names(nodes)
  x <- vapply(nodes, function(n) n$x, integer(1))
  y <- vapply(nodes, function(n) n$y, integer(1))
  col <- x - min(x) + 1L
  row <- max(y) - y + 1L

  styles <- vapply(
    ids,
    function(id) node_tikz_style(nodes[[id]], id %in% dag$adjusted),
    character(1)
  )
  text <- vapply(nodes, node_latex, character(1))
  cells <- ifelse(is.na(styles), text, paste0("|[", ids, "]| ", text))

  grid <- matrix("~", nrow = max(row), ncol = max(col))
  grid[cbind(row, col)] <- cells
  matrix_rows <- apply(grid, 1, paste, collapse = " & ")

  styled <- !is.na(styles)
  style_defs <- if (any(styled)) {
    paste0("  ", ids[styled], "/.style={", styles[styled], "}")
  }
  tikzset <- paste(
    c("\\tikzset{", paste(c("  every node/.style={ }", style_defs), collapse = ",\n"), "}"),
    collapse = "\n"
  )

  matrix <- paste0(
    "\\matrix(m)[matrix of nodes, row sep=2.6em, column sep=2.8em,",
    "text height=1.5ex, text depth=0.25ex]\n",
    "{\n",
    paste0("  ", matrix_rows, "  \\\\\n", collapse = ""),
    "};"
  )

  edges <- vapply(dag$edges, function(e) {
    sprintf(
      "(m-%d-%d) edge [>=%s, bend left = %d, color = %s,%s,%s] node[auto] {$~$} (m-%d-%d)",
      row[[e$from]], col[[e$from]], dag$arrow, e$angle, e$color, e$lwd, e$lty,
      row[[e$to]], col[[e$to]]
    )
  }, character(1))
  path <- if (length(edges)) {
    paste0("\\path[->,font=\\scriptsize,>=angle 90]", paste(edges, collapse = ""), ";")
  }

  paste(
    c(tikzset, "\\begin{tikzpicture}[>=latex]", matrix, path, "\\end{tikzpicture}"),
    collapse = "\n"
  )
}

# Preamble lines shared by the browser preview and the standalone document, so
# both typeset the picture the same way.
tikz_preamble <- function(font = "sans") {
  if (identical(font, "sans")) "\\renewcommand{\\familydefault}{\\sfdefault}"
}

# A complete LaTeX document that compiles to the cropped figure.
tikz_document <- function(tikz, font = "sans", padding = 0) {
  paste(
    c(
      sprintf("\\documentclass[tikz,svgnames,border=%spt]{standalone}", format(padding)),
      sprintf("\\usetikzlibrary{%s}", paste(tikz_libraries, collapse = ",")),
      tikz_preamble(font),
      "\\begin{document}",
      tikz,
      "\\end{document}",
      ""
    ),
    collapse = "\n"
  )
}
