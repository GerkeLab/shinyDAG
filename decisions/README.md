# Decisions

Choices made in the 2.0 overhaul that the code alone doesn't explain. Each entry says what was decided, why, and what it costs. Add new entries at the bottom. When a decision is reversed, say so in a new entry and leave the old one as it is.

Entries 1 to 13 are dated 2026-12-23, and later entries give their own date. Where an entry rests on something read in documentation and not tested, it says so.

## 1. TikZ is typeset in the browser

Decision: the preview and the SVG and PNG downloads come from a TeX engine compiled to WebAssembly (`isomorphic-tikzjax` 0.1.1) that runs in a web worker. R only writes the TikZ.

Why: version 1 needed LaTeX, ImageMagick and poppler on the server. That is why it shipped as a Docker image, and a local install failed without the right LaTeX packages (issue #24). With the engine in the browser, the app needs no LaTeX and can run on a static host.

Alternatives: `@rod2ik/tikzjax` 1.6.0 failed on `~`, `\$` and umlauts when tested with the labels shinyDAG produces. The texlyre-busytex build of BusyTeX, a full pdfLaTeX for the browser, is AGPL, and its README puts the download at 120 MB or more. That README was read, not tested.

Cost: figures are set in Computer Modern, where version 1 used Helvetica. The engine sends `\$` to a font it doesn't ship, so `tikz.js` redefines `\textdollar`. In the test run, 42 of 46 label and style cases compiled unchanged. The other four all contained `\$` and compiled once `\textdollar` was redefined.

## 2. The engine is loaded from a CDN

Decision: `engine_config()` points at pinned jsDelivr URLs. No engine files are in the package.

Why: the engine's DVI-to-SVG converter (`@prinsss/dvi2html`) is GPL-3 and this package is MIT. The engine and its fonts are also about 8 MB, which would trigger R CMD check's installed-size note at 5 MB.

Cost: the preview needs an internet connection to fetch the engine. The rest of the app, including the `.tex` and R downloads, works without one. The licenses named here are the ones each upstream package declares. Nobody with legal training has reviewed them.

Open: whether the hosted site should carry its own copy of the engine, so that it doesn't depend on jsDelivr and npm staying up.

## 3. Text in the figure is converted to outlines

Decision: after the engine returns an SVG, `tikz.js` replaces every text element with glyph outlines, using opentype.js 1.3.4 (MIT, shipped in `inst/www/lib/`) and the BaKoMa TrueType fonts.

Why: the engine's SVG refers to Computer Modern by font name. It displays correctly only where those web fonts are loaded, so a downloaded file would show the wrong glyphs in Word, PowerPoint, Inkscape or Illustrator.

Cost: text in the SVG can't be selected or searched. The PDF from local LaTeX keeps selectable text.

## 4. A custom sketch pad replaces plotly

Decision: the pad is about 430 lines of JavaScript with no dependencies (`inst/www/pad.js`), drawing an SVG. R holds the DAG. The pad reports what the user did and redraws what R sends back.

Why: measured against the webR package repository for R 4.6, plotly and its dependencies would add about 46 MB of package downloads to a first visit. The old pad also depended on how plotly reports dragged annotations, which is not a documented interface.

Cost: the JavaScript is ours to maintain.

## 5. Base R for data handling

Decision: nodes and edges are plain lists edited by the `dag_*()` functions. The package does not import dplyr, tidyr or purrr.

Why: tidyr pulls in stringi, which is 14 MB of browser download, and a tidyr API change is what broke version 1 (issue #30). The data are a handful of small lists.

Cost: this departs from the tidyverse style used elsewhere. Adding dplyr and purrr back would cost about 4 MB.

## 6. Form inputs report edits as events

Decision: inputs inside `.shinydag-mirror` show DAG state. `app.js` stops Shiny from sending their values. It sends `input$edit` with the input's name, its value, and the item the Style inputs were showing. A refill from R is never sent back.

Why: with ordinary two-way inputs, a value that R had filled in for one node could arrive back after another node was selected, and R then applied it to the wrong node. In testing this produced a rename aimed at the wrong node, refused only because the name was already taken. It gets likelier when R runs in the browser and is slower. The same mechanism could let rapid undo cut off the redo history. That part was reasoned through and not observed.

Cost: these inputs don't behave like normal Shiny inputs. `input$exposure`, `input$node_name` and the rest are not usable on the server. The server refills an input only when it shows something the DAG doesn't hold, so an edit that matches the DAG can't start a refill loop. An earlier version of this code did loop.

## 7. The static site turns on cross-origin isolation

Decision: `dev/build-site.R` adds a script to the exported page that appends `coi=1` to the address.

Why: dagitty calls its JavaScript engine through the V8 package. Under webR that works on the SharedArrayBuffer channel and fails on the PostMessage channel. Both were tested. Browsers allow SharedArrayBuffer only on a cross-origin isolated page. Static hosts such as GitHub Pages can't send the headers for that, and Shinylive's service worker adds them when the address carries `coi=1`.

Cost: anything the page loads from another origin must allow cross-origin use. The engine and fonts on jsDelivr do.

## 8. The static site carries an installed copy of the package

Decision: the build installs shinyDAG into `lib/` inside the app folder, and the site's `app.R` loads it from there.

Why: Shinylive bundles packages it can find as WebAssembly binaries, and shinyDAG isn't published anywhere it looks. The package has no compiled code, so a copy installed on any machine runs unchanged under WebAssembly. This avoids setting up R-universe or a WebAssembly build.

Cost: `dev/site-app.R` has to name shinyDAG's dependencies itself, because Shinylive can't see inside the installed copy.

## 9. PDF export is for local use only

Decision: `run_app(pdf = NULL)` offers PDF downloads only in an interactive session with tinytex and `pdflatex` present. The static site and server deployments leave it off unless asked.

Why: PDF export runs LaTeX on text the user typed. Shell escape is forced off and writes are confined to a temporary directory. Reads can't be confined: since TeX Live 2026 the `openin_any` setting does nothing, so a document can read any file the R process can. The first version of this code set `openin_any`, and a test showed it had no effect.

Cost: visitors to the hosted site can't download a PDF. They get SVG, PNG and `.tex`.

## 10. Saved DAGs are JSON, and bookmarks are gone

Decision: File > Save writes JSON, File > Open reads it, and the browser keeps an autosave in local storage. Shiny's server-side bookmarks are removed.

Why: server bookmarks need a server that stores state. JSON is readable and can be checked on the way in. `dag_from_json()` rebuilds a file through the same functions that edit a DAG, so a file can't put the app into a state the app itself couldn't reach.

Cost: bookmark links made with version 1 no longer work. They pointed at the old server, which is gone.

## 11. dagitty works on node ids

Decision: `dag_diagnostics()` builds the dagitty model from internal ids (`n1`, `n2`) and maps the results back to names.

Why: version 1 pasted node names into dagitty syntax and failed on quotes and other special characters. With ids, any name is safe.

## 12. Adjustment sets respect what is already adjusted for

Decision: as in version 1, the sets shown are the minimal sufficient sets that include the nodes the user has adjusted for. The panel says so whenever a node is adjusted.

Why: this is how `dagitty::adjustmentSets()` treats adjusted nodes. Adjusting for a harmless extra node adds it to every set, and adjusting for a mediator leaves no valid set. Both were checked. It also keeps the behavior version 1 users know. Without the label, the list reads as if it ignored the current adjustment.

## 13. The exported R script reverses the y axis for ggdag

Decision: `dag_r_code()` writes dagitty coordinates with y measured downward, and adds `scale_y_reverse()` to the ggdag plot.

Why: dagitty measures y downward and ggplot2 measures it upward. Without the reversal, a test run drew the ggdag plot upside down relative to the sketch.

## 14. One check job tests PDF export against TinyTeX

Date: 2026-12-24.

Decision: in the R CMD check workflow, the Ubuntu job on the release version of R installs TinyTeX, so the PDF export tests run there. The other jobs have no LaTeX and skip those tests.

Why: the README tells people without LaTeX to install TinyTeX. A fresh TinyTeX has no TikZ and no `standalone` class, so the first export depends on `tinytex::latexmk()` fetching them, and a missing `standalone.cls` is what broke local installs of version 1 (issue #24). The job starts from that same bare state on every run.

Cost: the job needs CTAN to be reachable while the tests run. None of this was tried locally, because this machine has a full TeX Live and no TinyTeX. It is unverified until the workflow first runs on GitHub.

## 15. The site is opened in a browser before it is published

Date: 2026-12-24.

Decision: the site workflow runs `dev/check-site.R` between building and publishing. The script serves the site under `/shinyDAG/`, as GitHub Pages will, opens it in headless Chrome with a fresh profile, loads an example and waits for the figure and the dagitty results. If a step fails, nothing is published.

Why: a complete-looking `site/` folder says little about whether the app starts. On 2026-12-23 the same build ran in Chrome and showed a blank page in another browser that would not register the service worker. Until that day the site had only been opened in a browser that had already visited it, so a true first visit had never been tested.

Cost: publishing now also depends on headless Chrome on the runner and on the runner reaching jsDelivr, since the figure needs the TeX engine. The script passes on this machine. Its behavior on a GitHub runner is unverified until the workflow first runs.

## 16. The Pages workflow is our own, and it fails when Pages is off

Date: 2026-12-24.

Decision: `site.yaml` is written for this repository. Its upload and deploy steps follow the reusable `deploy-app` workflow from posit-dev/r-shinylive, and use the action versions in GitHub's own starter workflow for static Pages sites as of 2026-12-24 (`upload-pages-artifact@v3`, `deploy-pages@v5`). It has no guard that skips the deploy job while GitHub Pages is turned off.

Why: the reusable workflow exports an app directory as it stands. This site first installs the package into the app (entry 8) and adds the isolation redirect (entry 7), which `dev/build-site.R` does. A guard that skipped publishing when Pages looked off could also hide a real failure, so the job is left to fail with GitHub's own message.

Cost: the action versions in `site.yaml` are ours to keep current. If commits reach the default branch before Pages is turned on, the deploy job fails until it is.

## 17. The README had a cold read before release

Date: 2026-12-24.

Decision: a reviewer that had seen none of the working notes read the rendered README and checked its claims against public sources. Each finding was checked against its source before the README changed.

Why: the README is the first thing a new user reads, and everyone who worked on the rewrite shared the same assumptions about it.

What changed:

- The worked example now follows the paper. Hernán et al. (2004) assume for simplicity that treatment has no effect, which is why the DAG has no arrow from E to D, and the square around C means the analysis is restricted to patients who did not drop out. The first draft said neither, and described L as symptoms only. The paper's L also covers CD4 count and viral load. All three points were read in the paragraph that introduces Figure 6a.
- The adjustment sets are for the total effect, which is dagitty's default. The README says so, and so does the heading in the app.
- The draft gave a formatted citation with three authors for the Zenodo DOI. The Zenodo record lists two creators, and its latest version is v0.1.0 from 2018. The README now names the three developers and gives the DOI without a formatted citation.
- "The port changes at each start" was wrong. Shiny reuses its last port within an R session, so the port changes when R is restarted.
- The TeX engine's licenses are named by component: LPPL for isomorphic-tikzjax, the BaKoMa license for its fonts, GPL for dvi2html.
- TikZ is introduced where it first appears, and two web terms the reader didn't need were removed.

Left as it was: the install line and the links to `NEWS.md` and this file work only once this branch is the default branch.

Open: whether to archive version 2 on Zenodo with all three developers as creators, so the DOI matches the credit line.

## 18. The workflows were reviewed before their first run

Date: 2026-12-24.

Decision: because neither workflow can run until the branch is pushed, a second reviewer read both against the current source of each action they use, and the test suite was run against the package versions a runner will install.

Why: this machine had older versions of 16 packages than CRAN, among them shiny (1.14.0 here, 1.16.1 on CRAN), chromote and tinytex. A runner installs the newest, and so does anyone installing shinyDAG for the first time. With the newer versions in a scratch library, all tests passed, the app looked the same pixel for pixel, and the site built and passed its browser check.

What changed: every job got a `timeout-minutes` limit, since a hung headless Chrome would otherwise run for six hours, and `deploy-pages` moved from v4 to v5.

Cost: none of this replaces a real run. Known weak points are the CTAN mirror during the TinyTeX job and Chrome startup on a runner. Shinylive also warns during the build when a local package is newer than its WebAssembly build (curl and V8 on 2026-12-24). The warning is harmless, because the site ships the WebAssembly versions.

## 19. Zenodo takes its creators from `.zenodo.json`

Date: 2026-12-24.

Decision: a `.zenodo.json` file sets the title, the license and the three developers as creators for the Zenodo record that each GitHub release produces. The version 1 screenshots in `Figures/` are removed in the same commit, since the README no longer uses them.

Why: without the file, Zenodo builds the creator list from GitHub's contributor statistics. The two records from 2018 list two creators, one of them by GitHub handle, and give the license as "other". The README credits three developers, and the package is MIT licensed.

Cost: the file has names only. No affiliation or ORCID iD was confirmed for anyone, so none is given. They can be added to the file, or on the record at Zenodo. Version 1.0.0 was never archived on Zenodo, so the record goes from 0.1.0 straight to 2.0.0.

