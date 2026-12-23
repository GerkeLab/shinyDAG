example_dag <- function(slug) {
  load_examples(test_path("..", "..", "inst", "examples"))[[slug]]$dag
}

# E -> M -> Y with confounder C: the smallest DAG that exercises every code path.
small_dag <- function() {
  dag <- dag_new()
  dag <- dag_add_node(dag, 1, 2, "E")
  dag <- dag_add_node(dag, 2, 2, "M")
  dag <- dag_add_node(dag, 3, 2, "Y")
  dag <- dag_add_node(dag, 1, 1, "C")
  dag <- dag_toggle_edge(dag, "n1", "n2")
  dag <- dag_toggle_edge(dag, "n2", "n3")
  dag <- dag_toggle_edge(dag, "n4", "n1")
  dag <- dag_toggle_edge(dag, "n4", "n3")
  dag <- dag_set_exposure(dag, "n1")
  dag_set_outcome(dag, "n3")
}
