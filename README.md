# optBuck

optBuck simulates bucking: for each stem it finds the cutting pattern that gives the highest total value under a
given set of assortments and prices. It reads and writes StanForD 2010 files (`.hpr`, `.pin`) and has a Shiny app.
It works for Norway spruce and Scots pine. It does three things:

* **Simulate** how prices, assortments and their requirements change bucking and value. Compare two scenarios
  on stems from the national forest inventory, a tree list or an `.hpr` file (tab 3).
* **Tune** a price matrix so that bucking follows a buyer's demand matrix at the lowest loss of value (tab 4).
* **Evaluate** a harvester's production file: compare the recorded bucking with the best possible bucking
  (tab 5).

## Quick start

```r
install.packages("remotes")
remotes::install_github("SmartForest-no/optBuck", upgrade = "never")

optBuck::run_app()
```

The app opens in Norwegian; the switch at the top right changes to English. Everything runs on your own
computer, and no data leaves it. To try it, use `example.hpr`, an anonymised extract of a real harvester file
(376 stems) that comes with the package:

```r
system.file("extdata", "example.hpr", package = "optBuck")
```

## The five tabs

### 1 Stems

Choose the stems: a selection from the Norwegian national forest inventory (NFI), your own tree list, or the
measured stems of one or more `.hpr` files. For `.hpr` files, confirm which species group is spruce or pine. The
tab shows stems per species, DBH and height distributions, and why any stem was left out.

### 2 Assortment specifications and prices

<img src="man/figures/app-assortments.png" width="100%" alt="Tab 2: scenarios A and B with assortments and price matrices">

Two scenarios, A and B, each with its own assortments (limits, lengths, volume rule, flat or matrix price) and
price matrices. Load them from an `.hpr` or `.pin` file or a spreadsheet, or edit them by hand. B starts as a
copy of A, and differences between the two are highlighted. Each scenario can be downloaded as a spreadsheet or
a `.pin` instruction, and for `.hpr` stems as an `.hpr` file with the simulated logs.

### 3 Simulator

<img src="man/figures/app-simulator.png" width="100%" alt="Tab 3: comparison of scenario A and B">

Press *Run optimizer* to get the best cutting pattern of every stem under A and under B. The result shows value,
kr per m³, volumes, log counts and length distributions per assortment, and which stems changed pattern. Use it
to test a price list on a forest type (species, maturity class, site class, county, altitude) before it is used.
The results describe the selected trees, not a per-hectare estimate.

### 4 Price tuning

Pick sawlog assortments that have a demand matrix (a target distribution over lengths and diameter classes), for
example from the buyer's `.hpr` or `.pin` file. optBuck adjusts the prices and shows the degree of fit before and
after, the cost in total value and the new price matrices. *Use tuned prices in scenario B* carries them over.

### 5 Bucking analysis

<img src="man/figures/app-bucking-analysis.png" width="100%" alt="Tab 5: bucking yield index per species and per stem">

Choose an `.hpr` file and press *Run the check*. The harvester's recorded bucking is compared with the best
possible bucking under the file's own products, prices and quality codes. You get the bucking yield index per
species and per stem, the effect of manual cuts, quality defects, top diameter and length distribution, and a
PDF report.

## Input data

* **NFI.** Plots and trees from the Norwegian national forest inventory (Landsskogtakseringen, NIBIO),
  licence [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). Please cite *Landsskogtakseringen, NIBIO*.
  Tree and plot numbers are random and there are no coordinates. Stem profiles are built on first use of the
  NFI source (about 3 minutes, once).
* **`.hpr` and `.pin` (StanForD 2010).** Production files (`.hpr`, also `.hpr.gz` or in a `.zip`, up to 200 MB
  each, several files at once) and product instructions (`.pin`). Names, coordinates and dates are never read
  for the analysis; coordinates are never written.
* **Tree list.** A CSV or xlsx file, one row per tree:

  | Column | Content |
  |--------|---------|
  | `tree_id` | required, unique within its plot |
  | `species` | required: `spruce` or `pine` |
  | `dbh` | required, cm over bark at 1.3 m |
  | `height` | optional, m; missing heights are estimated |
  | `plot_id` | optional, groups trees for the height model |

  A template is in the app, and an example in `inst/extdata/demo/tree_list_example.csv`.

## Using optBuck from R

```r
library(optBuck)
f <- system.file("extdata", "example.hpr", package = "optBuck")

defs <- read_hpr(f)                      # products, prices and species groups of the file
x <- bucking_check(f)                    # recorded against best possible bucking (about 10 s)
x$key_figures[, c("scope", "stems", "value_rec", "value_opt", "yield")]

r <- buck_hpr(f, workers = 1)            # best bucking of the measured stems under the file's instruction
r$product_summary

sc <- hpr_scenario(f)                    # the file's assortments and prices as a scenario
write_pin(sc, tempfile(fileext = ".pin"))     # as a product instruction for the harvester
write_hpr(r, f, tempfile(fileext = ".hpr"), scenario = sc)   # simulated logs as an .hpr
```

`?bucking_check`, `?buck_hpr`, `?buck_stem` (a single tree from DBH and height) and the other help pages have
more examples.

## Methods in brief

* **Optimiser.** For each stem, dynamic programming (backward induction) over a 10 cm grid finds the log
  sequence with the highest total value. Ties go to fewer logs, then the higher-priority assortment, then the
  longer log. Results do not depend on the number of cores.
* **Stems.** NFI and tree-list stems are modelled with `taperNOR` (Norwegian taper and bark functions). `.hpr`
  stems use the harvester's measured profile, with positions counted from the felling cut.
* **Rules from the file.** Limits, length classes, price diameter class and the price-volume method (for example
  top cylinder, Norwegian mid, StanForD mid) are taken from the product definition, so the price list and the
  volume rule steer the result as they do in the machine.
* **Bucking yield index.** The sum of the value of the harvester's recorded logs divided by the sum of the best
  possible value, over the stems checked. 100 % means the harvester matched the optimum; the recorded value
  can exceed it, because the harvester cuts at any centimetre within a length class. The best possible bucking
  uses the same price list, volume rule and diameter as the recorded logs, so the two differ only in where the
  stem was cut. Stems with incomplete or unpriced recorded logs are left out and counted.
* **Price tuning.** Prices of the selected sawlog assortments are raised or lowered per diameter and length
  class in steps, bucking the sample again each time, until the share of logs in each class is close to the
  target or no further improvement is found. The best iteration is returned.

## Citation, licence and contact

* Cite as in [`CITATION.cff`](CITATION.cff), or run `citation("optBuck")`.
* Code: MIT, copyright NIBIO ([`LICENSE`](LICENSE)). NFI data: CC BY 4.0
  ([`inst/extdata/nfi/LICENSE-data.md`](inst/extdata/nfi/LICENSE-data.md)). Fonts: Inter, SIL Open Font License.
* Funded by SFI SmartForest ([www.smartforest.no](https://www.smartforest.no)), Centre for Research-based Innovation. Developed at NIBIO.
* Contact: Lennart Noordermeer, NIBIO. Questions and errors:
  [GitHub issues](https://github.com/SmartForest-no/optBuck/issues).
