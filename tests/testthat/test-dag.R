test_that("nodes get sequential ids and unused letters as names", {
  dag <- dag_new()
  dag <- dag_add_node(dag, 1, 1)
  dag <- dag_add_node(dag, 2, 1)
  expect_named(dag$nodes, c("n1", "n2"))
  expect_identical(unname(node_names(dag)), c("A", "B"))
  # ids are never reused, so a deleted node can't be confused with a new one
  dag <- dag_delete_node(dag, "n1")
  dag <- dag_add_node(dag, 3, 1)
  expect_named(dag$nodes, c("n2", "n3"))
  expect_identical(unname(node_names(dag)), c("B", "A"))
})

test_that("a grid cell holds one node and nodes stay on the grid", {
  dag <- dag_add_node(dag_new(), 1, 1)
  expect_error(dag_add_node(dag, 1, 1), class = "shinydag_error")
  expect_error(dag_add_node(dag, 0, 1), class = "shinydag_error")
  expect_error(dag_add_node(dag, grid_cols + 1, 1), class = "shinydag_error")
  dag <- dag_add_node(dag, 2, 1)
  expect_error(dag_move_node(dag, "n2", 1, 1), class = "shinydag_error")
  moved <- dag_move_node(dag, "n2", 5, 3)
  expect_identical(c(moved$nodes$n2$x, moved$nodes$n2$y), c(5L, 3L))
  # dropping a node where it already is changes nothing
  expect_identical(dag_move_node(dag, "n2", 2, 1), dag)
})

test_that("names are required, unique, and reset a custom label when changed", {
  dag <- dag_add_node(dag_add_node(dag_new(), 1, 1, "A"), 2, 1, "B")
  expect_error(dag_rename_node(dag, "n2", "A"), class = "shinydag_error")
  expect_error(dag_rename_node(dag, "n2", "  "), class = "shinydag_error")
  dag <- dag_style_node(dag, "n1", label = "$A_0$")
  expect_identical(dag$nodes$n1$label, "$A_0$")
  expect_identical(dag_rename_node(dag, "n1", "A")$nodes$n1$label, "$A_0$")
  renamed <- dag_rename_node(dag, "n1", " Age ")
  expect_identical(renamed$nodes$n1$name, "Age")
  expect_identical(renamed$nodes$n1$label, "")
})

test_that("a label equal to the default is not stored as custom", {
  dag <- dag_add_node(dag_new(), 1, 1, "a_b")
  expect_identical(dag_style_node(dag, "n1", label = "a\\_b")$nodes$n1$label, "")
  expect_error(dag_style_node(dag, "n1", color_fill = "NotAColour"), class = "shinydag_error")
})

test_that("drawing an edge adds it, repeats remove it, the reverse flips it", {
  dag <- dag_add_node(dag_add_node(dag_new(), 1, 1), 2, 1)
  dag <- dag_toggle_edge(dag, "n1", "n2")
  expect_named(dag$edges, "n1_n2")
  flipped <- dag_toggle_edge(dag, "n2", "n1")
  expect_named(flipped$edges, "n2_n1")
  expect_length(dag_toggle_edge(dag, "n1", "n2")$edges, 0)
  expect_error(dag_toggle_edge(dag, "n1", "n1"), class = "shinydag_error")
  expect_error(dag_toggle_edge(dag, "n1", "n9"), class = "shinydag_error")
})

test_that("an edge that would close a cycle is refused", {
  dag <- small_dag()
  expect_snapshot(dag_toggle_edge(dag, "n3", "n4"), error = TRUE)
  expect_false(has_directed_path(dag$edges, "n3", "n1"))
  expect_true(has_directed_path(dag$edges, "n4", "n3"))
})

test_that("deleting a node removes its edges and roles", {
  dag <- dag_set_adjusted(small_dag(), "n4")
  dag <- dag_delete_node(dag, "n1")
  expect_named(dag$edges, c("n2_n3", "n4_n3"))
  expect_identical(dag$exposure, character())
  expect_identical(dag$outcome, "n3")
  expect_identical(dag_delete_node(dag, "n4")$adjusted, character())
})

test_that("a node holds one role at a time", {
  dag <- dag_set_adjusted(small_dag(), c("n4", "n2"))
  expect_setequal(dag$adjusted, c("n2", "n4"))
  # exposure and outcome can't be adjusted for
  expect_identical(dag_set_adjusted(dag, c("n1", "n3", "n4"))$adjusted, "n4")
  swapped <- dag_set_exposure(dag, "n3")
  expect_identical(swapped$exposure, "n3")
  expect_identical(swapped$outcome, character())
  taken <- dag_set_outcome(dag, "n4")
  expect_identical(taken$adjusted, "n2")
  expect_identical(dag_set_exposure(dag, "")$exposure, character())
})

test_that("edge and figure options are validated", {
  dag <- small_dag()
  styled <- dag_style_edge(dag, "n4_n3", angle = 30.4, color = "DarkRed", lty = "dashed", lwd = "thick")
  expect_identical(styled$edges$n4_n3[c("angle", "color", "lty", "lwd")],
                   list(angle = 30L, color = "DarkRed", lty = "dashed", lwd = "thick"))
  expect_error(dag_style_edge(dag, "n4_n3", angle = 270), class = "shinydag_error")
  expect_error(dag_style_edge(dag, "n4_n3", lty = "wavy"), class = "shinydag_error")
  expect_error(dag_style_edge(dag, "n9_n1", angle = 0), class = "shinydag_error")
  expect_identical(dag_set_options(dag, arrow = "hooks", font = "serif", padding = 4)[c("arrow", "font", "padding")],
                   list(arrow = "hooks", font = "serif", padding = 4))
  expect_error(dag_set_options(dag, arrow = "banana"), class = "shinydag_error")
  expect_error(dag_set_options(dag, padding = -1), class = "shinydag_error")
})

test_that("next_free_cell() reads the grid from the top left", {
  dag <- dag_new()
  expect_identical(next_free_cell(dag), c(x = 1L, y = grid_rows))
  dag <- dag_add_node(dag, 1, grid_rows)
  expect_identical(next_free_cell(dag), c(x = 2L, y = grid_rows))
})
