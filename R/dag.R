# A DAG is a plain list, so it serializes to JSON and compares with identical():
#   nodes    named list, id -> list(name, x, y, label, color_text, color_fill, color_draw)
#   edges    named list, "<from>_<to>" -> list(from, to, angle, color, lty, lwd)
#   exposure, outcome   node id, or character() for none
#   adjusted            node ids
#   arrow, font, padding   figure-wide options
#
# Nodes sit on an integer grid with y increasing upward. The grid is what makes
# the TikZ `matrix of nodes` layout possible, so two nodes never share a cell.

grid_cols <- 12L
grid_rows <- 7L

arrow_tips <- c(
  "stealth", "stealth'", "diamond", "triangle 90", "hooks",
  "triangle 45", "triangle 60", "hooks reversed", "*"
)
line_types <- c("solid", "dashed")
line_widths <- c(
  "ultra thin", "very thin", "thin", "semithick", "thick", "very thick",
  "ultra thick"
)
font_families <- c("sans", "serif")

dag_new <- function() {
  list(
    nodes = list(),
    edges = list(),
    exposure = character(),
    outcome = character(),
    adjusted = character(),
    arrow = "stealth",
    font = "sans",
    padding = 0
  )
}

node_default <- function(name, x, y) {
  list(
    name = name,
    x = as.integer(x),
    y = as.integer(y),
    label = "",
    color_text = "Black",
    color_fill = "White",
    color_draw = "Black"
  )
}

edge_default <- function(from, to) {
  list(
    from = from,
    to = to,
    angle = 0L,
    color = "Black",
    lty = "solid",
    lwd = "thin"
  )
}

edge_key <- function(from, to) paste0(from, "_", to)

node_names <- function(dag) {
  vapply(dag$nodes, function(n) n$name, character(1))
}

# Node ids named by node name, the shape select inputs want for `choices`.
node_choices <- function(dag) {
  stats::setNames(as.character(names(dag$nodes)), node_names(dag))
}

next_node_id <- function(dag) {
  used <- as.integer(sub("^n", "", names(dag$nodes)))
  paste0("n", max(0L, used) + 1L)
}

next_node_name <- function(dag) {
  taken <- node_names(dag)
  free <- setdiff(LETTERS, taken)
  if (length(free)) {
    return(free[[1]])
  }
  i <- 1L
  while (paste0("V", i) %in% taken) {
    i <- i + 1L
  }
  paste0("V", i)
}

node_at <- function(dag, x, y) {
  hit <- vapply(dag$nodes, function(n) n$x == x && n$y == y, logical(1))
  names(dag$nodes)[hit]
}

# First free cell, reading the grid like a page: top row first, left to right.
next_free_cell <- function(dag) {
  for (y in rev(seq_len(grid_rows))) {
    for (x in seq_len(grid_cols)) {
      if (!length(node_at(dag, x, y))) {
        return(c(x = x, y = y))
      }
    }
  }
  dag_abort("The grid is full.")
}

check_node <- function(dag, id) {
  if (length(id) != 1 || !id %in% names(dag$nodes)) {
    dag_abort("That node no longer exists.")
  }
}

check_cell <- function(dag, x, y, ignore = character()) {
  inside <- x >= 1 && x <= grid_cols && y >= 1 && y <= grid_rows
  if (!isTRUE(inside)) {
    dag_abort("Nodes have to stay on the grid.")
  }
  if (length(setdiff(node_at(dag, x, y), ignore))) {
    dag_abort("Another node is already in that spot.")
  }
}

check_name <- function(dag, name, ignore = character()) {
  if (!nzchar(name)) {
    dag_abort("A node needs a name.")
  }
  others <- node_names(dag)[setdiff(names(dag$nodes), ignore)]
  if (name %in% others) {
    dag_abort('"', name, '" is already the name of another node.')
  }
}

dag_add_node <- function(dag, x, y, name = NULL) {
  x <- as.integer(x)
  y <- as.integer(y)
  check_cell(dag, x, y)
  name <- trimws(name %||% next_node_name(dag))
  check_name(dag, name)
  dag$nodes[[next_node_id(dag)]] <- node_default(name, x, y)
  dag
}

dag_move_node <- function(dag, id, x, y) {
  check_node(dag, id)
  x <- as.integer(x)
  y <- as.integer(y)
  check_cell(dag, x, y, ignore = id)
  dag$nodes[[id]]$x <- x
  dag$nodes[[id]]$y <- y
  dag
}

# Renaming resets a custom LaTeX label, which would otherwise show the old name.
dag_rename_node <- function(dag, id, name) {
  check_node(dag, id)
  name <- trimws(name)
  check_name(dag, name, ignore = id)
  if (!identical(dag$nodes[[id]]$name, name)) {
    dag$nodes[[id]]$name <- name
    dag$nodes[[id]]$label <- ""
  }
  dag
}

dag_style_node <- function(dag, id, label = NULL, color_text = NULL,
                           color_fill = NULL, color_draw = NULL) {
  check_node(dag, id)
  node <- dag$nodes[[id]]
  if (!is.null(label)) {
    # A label that only repeats the default is stored as "no custom label".
    node$label <- if (identical(label, escape_latex(node$name))) "" else label
  }
  node$color_text <- check_color(color_text %||% node$color_text)
  node$color_fill <- check_color(color_fill %||% node$color_fill)
  node$color_draw <- check_color(color_draw %||% node$color_draw)
  dag$nodes[[id]] <- node
  dag
}

dag_delete_node <- function(dag, id) {
  check_node(dag, id)
  dag$nodes[[id]] <- NULL
  touches <- vapply(dag$edges, function(e) id %in% c(e$from, e$to), logical(1))
  dag$edges <- dag$edges[!touches]
  dag$exposure <- setdiff(dag$exposure, id)
  dag$outcome <- setdiff(dag$outcome, id)
  dag$adjusted <- setdiff(dag$adjusted, id)
  dag
}

has_directed_path <- function(edges, from, to) {
  seen <- character()
  todo <- from
  while (length(todo)) {
    current <- todo[[1]]
    todo <- todo[-1]
    if (identical(current, to)) {
      return(TRUE)
    }
    if (current %in% seen) {
      next
    }
    seen <- c(seen, current)
    children <- unlist(lapply(edges, function(e) if (e$from == current) e$to))
    todo <- c(children, todo)
  }
  FALSE
}

# Drawing an edge that exists removes it; drawing its reverse flips it.
dag_toggle_edge <- function(dag, from, to) {
  check_node(dag, from)
  check_node(dag, to)
  if (identical(from, to)) {
    dag_abort("A node can't point to itself.")
  }
  key <- edge_key(from, to)
  if (!is.null(dag$edges[[key]])) {
    dag$edges[[key]] <- NULL
    return(dag)
  }
  edges <- dag$edges
  edges[[edge_key(to, from)]] <- NULL
  if (has_directed_path(edges, to, from)) {
    dag_abort(
      "That arrow would create a cycle, and a DAG can't have one: ",
      dag$nodes[[to]]$name, " already leads to ", dag$nodes[[from]]$name, "."
    )
  }
  edges[[key]] <- edge_default(from, to)
  dag$edges <- edges
  dag
}

check_edge <- function(dag, key) {
  if (length(key) != 1 || is.null(dag$edges[[key]])) {
    dag_abort("That arrow no longer exists.")
  }
}

dag_style_edge <- function(dag, key, angle = NULL, color = NULL, lty = NULL,
                           lwd = NULL) {
  check_edge(dag, key)
  edge <- dag$edges[[key]]
  if (!is.null(angle)) {
    edge$angle <- check_angle(angle)
  }
  edge$color <- check_color(color %||% edge$color)
  edge$lty <- check_choice(lty %||% edge$lty, line_types, "line type")
  edge$lwd <- check_choice(lwd %||% edge$lwd, line_widths, "line width")
  dag$edges[[key]] <- edge
  dag
}

dag_delete_edge <- function(dag, key) {
  check_edge(dag, key)
  dag$edges[[key]] <- NULL
  dag
}

# A node holds at most one role, so taking one gives up the others.
dag_set_exposure <- function(dag, id) {
  id <- as.character(id[nzchar(id)])
  if (length(id)) {
    check_node(dag, id)
  }
  dag$exposure <- id
  dag$outcome <- setdiff(dag$outcome, id)
  dag$adjusted <- setdiff(dag$adjusted, id)
  dag
}

dag_set_outcome <- function(dag, id) {
  id <- as.character(id[nzchar(id)])
  if (length(id)) {
    check_node(dag, id)
  }
  dag$outcome <- id
  dag$exposure <- setdiff(dag$exposure, id)
  dag$adjusted <- setdiff(dag$adjusted, id)
  dag
}

dag_set_adjusted <- function(dag, ids) {
  ids <- as.character(ids[nzchar(ids)])
  ids <- intersect(names(dag$nodes), ids)
  dag$adjusted <- as.character(setdiff(ids, c(dag$exposure, dag$outcome)))
  dag
}

dag_set_options <- function(dag, arrow = NULL, font = NULL, padding = NULL) {
  dag$arrow <- check_choice(arrow %||% dag$arrow, arrow_tips, "arrowhead")
  dag$font <- check_choice(font %||% dag$font, font_families, "font")
  if (!is.null(padding)) {
    dag$padding <- check_padding(padding)
  }
  dag
}

check_color <- function(x) {
  if (length(x) != 1 || !x %in% xcolors$color) {
    dag_abort("Unknown colour: ", paste(x, collapse = ", "))
  }
  x
}

check_choice <- function(x, choices, what) {
  if (length(x) != 1 || !x %in% choices) {
    dag_abort("Unknown ", what, ": ", paste(x, collapse = ", "))
  }
  x
}

check_angle <- function(x) {
  x <- suppressWarnings(as.integer(round(as.numeric(x))))
  if (length(x) != 1 || is.na(x) || abs(x) > 180L) {
    dag_abort("The bend angle has to be between -180 and 180.")
  }
  x
}

check_padding <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  if (length(x) != 1 || is.na(x) || x < 0 || x > 500) {
    dag_abort("Padding has to be between 0 and 500 pt.")
  }
  x
}
