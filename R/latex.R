# Escape a node name for LaTeX, leaving inline math such as `$x_1$` alone.
escape_latex <- function(x) {
  chunks <- chunk_math(x)
  is_math <- attr(chunks, "is_math")
  chunks[!is_math] <- vapply(chunks[!is_math], escape_latex_text, character(1))
  paste(chunks, collapse = "")
}

escape_latex_text <- function(x) {
  x <- gsub("\\", "\\textbackslash ", x, fixed = TRUE)
  x <- gsub("<", "\\textless ", x, fixed = TRUE)
  x <- gsub(">", "\\textgreater ", x, fixed = TRUE)
  x <- gsub("([#$%&_{}])", "\\\\\\1", x)
  # \~ and \^ are accent commands, so they need an empty argument to print.
  x <- gsub("~", "\\~{}", x, fixed = TRUE)
  x <- gsub("^", "\\^{}", x, fixed = TRUE)
  x
}

# Split text into alternating plain and math chunks. A `$` opens or closes math
# only if it is unescaped and touches something math-like, so "$5" and "$$"
# stay literal dollars. Returns the chunks with a logical `is_math` attribute.
chunk_math <- function(x) {
  chars <- strsplit(x, "")[[1]]
  n <- length(chars)
  dollars <- which(chars == "$")
  escaped <- dollars > 1L & chars[pmax(dollars - 1L, 1L)] == "\\"
  dollars <- dollars[!escaped]
  math_like <- vapply(dollars, function(i) {
    window <- paste(chars[max(i - 1L, 1L):min(i + 1L, n)], collapse = "")
    grepl("[[:alnum:]+=*{}.-]", window)
  }, logical(1))
  dollars <- dollars[math_like]

  n_pairs <- length(dollars) %/% 2L
  chunks <- character()
  is_math <- logical()
  add <- function(from, to, math) {
    if (from > to) {
      return()
    }
    chunks <<- c(chunks, paste(chars[from:to], collapse = ""))
    is_math <<- c(is_math, math)
  }
  pos <- 1L
  for (k in seq_len(n_pairs)) {
    open <- dollars[2L * k - 1L]
    close <- dollars[2L * k]
    add(pos, open - 1L, FALSE)
    add(open, close, TRUE)
    pos <- close + 1L
  }
  add(pos, n, FALSE)
  structure(chunks, is_math = is_math)
}
