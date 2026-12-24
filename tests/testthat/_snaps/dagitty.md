# dag_dagitty_code() writes names, roles and positions

    Code
      cat(dag_dagitty_code(dag_set_adjusted(small_dag(), "n4")))
    Output
      dag {
        "E" [exposure,pos="0,0"]
        "M" [pos="1,0"]
        "Y" [outcome,pos="2,0"]
        "C" [adjusted,pos="0,1"]
        "E" -> "M"
        "M" -> "Y"
        "C" -> "E"
        "C" -> "Y"
      }

---

    Code
      cat(dag_dagitty_code(small_dag(), use = "ids"))
    Output
      dag {
        n1 [exposure,pos="0,0"]
        n2 [pos="1,0"]
        n3 [outcome,pos="2,0"]
        n4 [pos="0,1"]
        n1 -> n2
        n2 -> n3
        n4 -> n1
        n4 -> n3
      }

# dag_r_code() produces a script that parses and rebuilds the DAG

    Code
      cat(code)
    Output
      library(dagitty)
      library(ggdag)
      library(ggplot2)
      
      dag <- dagitty('dag {
        "E" [exposure,pos="0,0"]
        "M" [pos="1,0"]
        "Y" [outcome,pos="2,0"]
        "Crohn\'s" [pos="0,1"]
        "E" -> "M"
        "M" -> "Y"
        "Crohn\'s" -> "E"
        "Crohn\'s" -> "Y"
      }')
      
      # Minimal sufficient adjustment sets for the effect of the exposure on the outcome
      adjustmentSets(dag)
      
      # dagitty measures y downward and ggplot2 upward, so the y axis is reversed
      # to draw the DAG the way it was sketched.
      ggdag_status(dag) +
        theme_dag() +
        scale_y_reverse(expand = expansion(c(0.2, 0.2)))

