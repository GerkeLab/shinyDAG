# an edge that would close a cycle is refused

    Code
      dag_toggle_edge(dag, "n3", "n4")
    Condition
      Error:
      ! That arrow would create a cycle, and a DAG can't have one: C already leads to Y.

