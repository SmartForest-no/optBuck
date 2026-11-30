# optBuck

**optBuck shows what a price list does to bucking, and how much value a harvester leaves in the stem.**
Given a stem's diameter profile and a set of assortments with prices, it finds the cutting pattern with the
highest total value for every stem. That makes it possible to answer questions such as:

* How much value did the harvester lose against the best possible bucking, on the stems of a real `.hpr` file?
* How does a change in the price list (a new length premium, a higher pulpwood price) steer the cutting pattern?
* How will a price list work on a given forest type, before it is used in the field?
* Which prices bring the harvester's log output closer to a buyer's demand matrix?
* Can the tuned prices go back to the harvester as a StanForD 2010 `.pin` or `.hpr` instruction?

optBuck is an R package with a Shiny app. It reads and writes StanForD 2010 files, and works for Norway spruce
and Scots pine.

<p align="center"><img src="man/figures/app-bucking-analysis.png" width="760" alt="Bucking analysis: yield index per species and per stem"></p>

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

### 1 Stems: choose the stems

<img src="man/figures/app-stems.png" width="720" alt="Tab 1: stems read from an .hpr file">

* **You do:** pick the stems: a selection from the Norwegian national forest inventory (NFI), your own tree
  list, or the measured stems of one or more `.hpr` files. For `.hpr` files you confirm which species group is
  spruce or pine.
* **You get:** stems per species, DBH and height distributions, and a note on every stem that was left out and why.
* **Typical use:** load a harvester file and check what was read before anything else.

### 2 Assortment specifications and prices: two scenarios, A and B

<img src="man/figures/app-assortments.png" width="720" alt="Tab 2: scenarios A and B with assortments and price matrices">

* **You do:** each scenario has its own assortments (limits, lengths, volume rule, flat or matrix price) and price
  matrices (top diameter by length). Load them from an `.hpr` or `.pin` file, from a spreadsheet, or edit them by
  hand. Scenario B starts as a copy of A.
* **You get:** two complete price lists to compare. Differences are highlighted. Each scenario can be downloaded
  as a spreadsheet, as a `.pin` product instruction, or (for `.hpr` stems) as an `.hpr` file with the simulated logs.
* **Typical use:** A is the current price list, B the proposed one.

### 3 Simulator: best bucking under A and B

<img src="man/figures/app-simulator.png" width="720" alt="Tab 3: simulator summary">

* **You do:** press *Run optimizer*.
* **You get:** the best cutting pattern of every stem under A and under B, with value, volume, kr per m³, log
  counts and length distributions per assortment, and the stems whose pattern changed between A and B.
  Results can be downloaded as tables.
* **Typical use:** test a price list on spruce or pine of a given maturity class, site class, county and altitude
  before it is used. Results describe the selected trees, not a per-hectare estimate.

### 4 Price tuning: prices towards a demand matrix

* **You do:** choose sawlog assortments that have a target (demand) distribution of lengths and diameter classes,
  for instance from the buyer's `.hpr` or `.pin` file.
* **You get:** adjusted prices, found by iterating bucking runs on a sample of your stems. The tab shows how
  close the logs come to the target before and after (degree of fit), the cost in total value, and the
  price matrices. *Use tuned prices in scenario B* carries them over.
* **Typical use:** find out how much the prices must change to get the logs the buyer wants, and what that costs.

### 5 Bucking analysis: harvester against best possible

* **You do:** choose an `.hpr` file and press *Run the check*.
* **You get:** the **bucking yield index** (recorded value divided by best possible value) per species and per
  stem, the cause side by side (manual cuts, quality defects, top diameter, length distribution) and a PDF report.
* **Typical use:** follow up an operator or machine over a job, or see how much of the loss is the price list
  and how much is the bucking.

## Input data

* **NFI.** Sanitized plots and trees from the Norwegian national forest inventory (Landsskogtakseringen, NIBIO),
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

**Limitations to know about**

* Files without stem profiles (only recorded logs, as in some older machines): the profile is estimated from
  DBH and the log diameters. The app and the report say how many stems were estimated.
* Files with only definitions (products and prices, no stems) can be used for assortments and prices, not for
  bucking.
* Stems with under-bark profiles and multi-tree stems are not used.
* Bark: the harvester's own bark function is used when it is `Swedish Zacco`, `Skogforsk 2004` for spruce, or
  none. Other bark functions fall back to the Norwegian model (`taperNOR::barkNOR()`), with a warning.
* Quality codes are used in tab 5 always, and in tabs 3 and 4 only when you tick *Use stem grades* (tab 2)
  and the file's instruction matches the scenario. Defects other than quality codes and waste zones are not modelled.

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
* Funded by SFI SmartForest, Centre for Research-based Innovation. Developed at NIBIO.
* Contact: Lennart Noordermeer, NIBIO. Questions and errors:
  [GitHub issues](https://github.com/SmartForest-no/optBuck/issues).
