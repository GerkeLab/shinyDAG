# shinyDAG 2.0.0

Version 2 is a rewrite. shinyDAG is now an R package, and the app runs either from R or in the browser as a static site. It no longer needs Docker or a server, and LaTeX is only needed for PDF export.

## Breaking changes

* Server bookmarks are gone. *File > Save* writes the DAG to a JSON file and *File > Open* reads it back, and the app keeps the current DAG in the browser between visits. Bookmarks and `.rds` files from version 1 can't be opened.

* The `.rds` downloads of dagitty and ggdag objects are replaced by an R script that rebuilds the DAG with dagitty and ggdag.

* PDF export is available only when the app runs from R on a machine with LaTeX and the tinytex package. The browser version exports SVG and PNG.

* Figures are set in Computer Modern, sans or serif. Version 1 used Helvetica.

* An arrow that would create a cycle is refused.

* The Dockerfiles are removed, along with the Travis build that published the Docker image.

## New features

* `run_app()` starts the app from R. Install the package with `pak::pak("GerkeLab/shinyDAG")`.

* The app also builds as a static [Shinylive](https://posit-dev.github.io/r-shinylive/) site, where R runs in the visitor's browser and no server is involved. `dev/build-site.R` builds the site, and a GitHub Actions workflow checks it in a browser and publishes it to GitHub Pages.

* The preview is typeset by a TeX engine in the browser, so drawing a DAG and exporting SVG, PNG or `.tex` needs no LaTeX installation.

* The sketch pad is new. Nodes are added, renamed, moved and connected directly on it, and each step can be undone and redone.

* Sketching, the preview, the exposure and outcome choices and the styling controls now share one page.

* SVG and PNG exports have their text converted to outlines, so they look the same wherever they are opened. PNG is rendered at 600 dpi.

## Bug fixes

* Adding an edge no longer fails with current versions of tidyr (#30). The app no longer uses tidyr.

* Label escaping is fixed in three cases: a caret is written as `\^{}`, text between two math chunks no longer repeats the closing dollar sign, and text after an unmatched `$` is no longer dropped.

## Internals

* The dependencies are shiny, bslib, dagitty, htmltools and jsonlite, all on CRAN. shinydashboard, plotly, the tidyverse packages, texPreview and shinyThings are no longer used.

* The DAG, TikZ and dagitty code is a set of plain functions with testthat tests, and a headless browser test covers the JavaScript.

* GitHub Actions run R CMD check, including the PDF export tests against TinyTeX on one job.
