# files that are not shinyDAG files are refused with a clear message

    Code
      dag_from_json("not json")
    Condition
      Error:
      ! That file isn't valid JSON.
    Code
      dag_from_json("{\"hello\": \"world\"}")
    Condition
      Error:
      ! That file doesn't look like a shinyDAG file.
    Code
      dag_from_json("{\"nodes\": \"oops\"}")
    Condition
      Error:
      ! That file doesn't look like a shinyDAG file.
    Code
      dag_from_json("{\"nodes\": [{\"id\": \"n1\", \"name\": \"A\", \"x\": 1}]}")
    Condition
      Error:
      ! That file doesn't look like a shinyDAG file.

