# shinyDAG

<!-- badges: start -->
[![R-CMD-check](https://github.com/GerkeLab/shinyDAG/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/GerkeLab/shinyDAG/actions/workflows/R-CMD-check.yaml)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.1288712.svg)](https://doi.org/10.5281/zenodo.1288712)
<!-- badges: end -->

shinyDAG is a Shiny app for drawing directed acyclic graphs (DAGs). You sketch the graph with the mouse, and the app typesets it as a publication-quality TikZ figure. Choose an exposure, an outcome and the variables you adjust for, and it uses [dagitty](https://www.dagitty.net) to list the minimal sufficient adjustment sets and the paths that are still open.

![The Build page of shinyDAG: a sketched DAG, its typeset preview, and the adjustment sets and open paths for the chosen exposure and outcome.](man/figures/README-app.png)

## Getting started

### In your browser

Open <https://gerkelab.github.io/shinyDAG/>. There is nothing to install.

The site is a folder of static files. R runs inside your browser through [Shinylive](https://posit-dev.github.io/r-shinylive/), so there is no server and the graph you draw stays on your computer. The first visit downloads about 50 MB before the app starts.

### From R

```r
# install.packages("pak")
pak::pak("GerkeLab/shinyDAG")
shinyDAG::run_app()
```

Running the app from R adds PDF export, which the browser version doesn't have. It needs the tinytex package and a LaTeX installation. If you have no LaTeX, [TinyTeX](https://yihui.org/tinytex/) is a small one:

```r
install.packages("tinytex")
tinytex::install_tinytex() # skip this line if you already have LaTeX
```

Start the app again and PDF appears in the Download menu. With TinyTeX the first export takes longer, because it fetches the LaTeX packages the figure needs.

Version 1 was run from a Docker image. That is no longer necessary, and the old code is still available at the [v1.0.0 tag](https://github.com/GerkeLab/shinyDAG/tree/v1.0.0).

## What the app does

You draw on a grid. Double-click the grid to add a node, and double-click a node to rename it. Drag nodes to arrange them. To connect two nodes, switch to *Draw arrows* and drag from one to the other. Drawing an arrow a second time removes it, drawing it in the other direction flips it, and an arrow that would create a cycle is refused. The toolbar has undo and redo.

Then pick an exposure and an outcome, and optionally the nodes you adjust for. shinyDAG lists the minimal sufficient adjustment sets, the open causal paths and the open non-causal paths. If you have already adjusted for some nodes, the sets shown are the ones that include them.

Select a node to change its label and colors, or an arrow to change its curve, color, line type and weight. Labels can contain LaTeX math such as `$\beta_1$`. The arrowhead, the font and the padding are set for the whole figure. The LaTeX page shows the TikZ code and lets you edit it by hand. Edits made there are not carried back to the sketch or the dagitty results.

The Download menu offers the figure as SVG or as a 600 dpi PNG, the TikZ source as a `.tex` file, and an R script that rebuilds the DAG with dagitty and [ggdag](https://CRAN.R-project.org/package=ggdag). *File > Save* writes the DAG to a small JSON file that *File > Open* reads back.

## A worked example

The app comes with a few example DAGs. One of them, *Differential Loss to Follow-Up*, reproduces Figure 6A of Hernán, Hernández-Díaz and Robins (2004) and is the DAG in the screenshot above.

The study asks whether antiretroviral therapy (E) changes the risk of AIDS (D). Immunosuppression (U) is unmeasured, L is the presence of symptoms such as fever, weight loss and diarrhea, and C is censoring. With E as the exposure, D as the outcome and C adjusted for, shinyDAG reports one open non-causal path:

```
E -> C <- L <- U -> D
```

Adjusting for censoring opens a path through the symptoms, which is selection bias. Add L to the adjusted nodes and the path closes. The adjustment sets say the same thing: with C adjusted for, the minimal sufficient sets are `{C, U}` and `{L, C}`, and U is not measured.

## Limitations

- The figure is typeset by a TeX engine that the page downloads from the jsDelivr CDN. The preview therefore needs an internet connection, even when you run shinyDAG from R.
- PDF export is only available from R. The browser version exports SVG and PNG.
- Figures are set in Computer Modern, sans or serif. Version 1 used Helvetica.
- Bookmarks and `.rds` files from version 1 can't be opened.
- The app keeps your current DAG in the browser between visits, but that copy belongs to one address. From R the port changes at each start, so save your work with *File > Save*, or keep the port fixed with `run_app(port = 4321)`.
- shinyDAG has been tested in Chrome only. If it doesn't work in your browser, please [open an issue](https://github.com/GerkeLab/shinyDAG/issues).

## Citing shinyDAG

shinyDAG was developed by Jordan Creed, Garrick Aden-Buie and Travis Gerke. If you use it, please cite:

> Creed J, Aden-Buie G, Gerke T. shinyDAG. doi:[10.5281/zenodo.1288712](https://doi.org/10.5281/zenodo.1288712)

The adjustment sets and paths come from dagitty, so please cite it too:

> Textor J, van der Zander B, Gilthorpe MS, Liśkiewicz M, Ellison GT. Robust causal inference using directed acyclic graphs: the R package 'dagitty'. *International Journal of Epidemiology* 2016;45(6):1887-1894. doi:[10.1093/ije/dyw341](https://doi.org/10.1093/ije/dyw341)

The worked example is from:

> Hernán MA, Hernández-Díaz S, Robins JM. A structural approach to selection bias. *Epidemiology* 2004;15(5):615-625. doi:[10.1097/01.ede.0000135174.63482.43](https://doi.org/10.1097/01.ede.0000135174.63482.43)

## Development

```r
devtools::load_all()
run_app()
devtools::test()
```

Two scripts build and check the static site:

```bash
Rscript dev/build-site.R site
Rscript dev/check-site.R site
```

The first writes the site to `site/`. The second opens it in headless Chrome, loads an example and waits for the figure and the dagitty results. To look at the site yourself, serve the folder with `httpuv::runStaticServer("site")`. It only works over https or from `localhost`.

GitHub Actions run R CMD check on every pull request, and build, check and publish the site from the default branch. The reasons behind the main design choices are recorded in [decisions/README.md](decisions/README.md), and [NEWS.md](NEWS.md) lists what changed in each version.

## License and credits

shinyDAG is released under the MIT license.

In the browser, R comes from [webR](https://docs.r-wasm.org/webr/latest/) by way of Shinylive. The TeX engine is [isomorphic-tikzjax](https://github.com/prinsss/node-tikzjax), a port of TikZJax. It is downloaded when the app runs and is not part of this package. It has its own licenses, among them the LPPL and the GPL. Text in exported figures is converted to outlines with [opentype.js](https://github.com/opentypejs/opentype.js), which is bundled under its MIT license.
