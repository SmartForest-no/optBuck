# optBuck

optBuck simulates bucking: for each stem it finds the cutting pattern that gives the highest total value under a
given set of assortments and prices. It reads and writes StanForD 2010 files (`.hpr`, `.pin`) and has a Shiny app.
It works for Norway spruce and Scots pine. It does three things:

* **Simulate** how prices, assortments and their requirements change bucking and value. Compare two sets of
  bucking instructions on stems from the national forest inventory, a tree list or an `.hpr` file.
* **Tune** a price matrix so that bucking follows a buyer's demand matrix.
* **Evaluate** a harvester's production file: compare the recorded bucking with the best possible bucking.

## Installation

optBuck needs R 4.1 or later. Install it from GitHub:

```r
install.packages("remotes")
remotes::install_github("SmartForest-no/optBuck", upgrade = "never")
```

The taper functions come from [taperNOR](https://cran.r-project.org/package=taperNOR) on CRAN (0.2.1 or later;
if an older version is installed, run `install.packages("taperNOR")` first). The height models for tree lists come
from [fieldPlot](https://github.com/lennartnoordermeer/fieldPlot), which the command above installs from GitHub.

## Quick start

```r
optBuck::run_app()
```

> **The default prices are illustrative.** The default price matrices, which a run uses when no prices are loaded,
> contain interpolated and temporary values. They are not a buyer's price list, and results computed with them say
> nothing about a market. Load your own prices for any real comparison.

To try it, use `example.hpr`, a synthetic harvester file that comes with the package: 610 invented stems
(spruce, pine and a few broadleaf) with stem grades, invented assortments, prices and demand matrices, and the
logs of a simulated operator. None of it comes from a real file.

```r
system.file("extdata", "example.hpr", package = "optBuck")
```

## The five tabs

### 1 Stem data

Choose the stems from one of three sources: the Norwegian national forest inventory (NFI; plots and trees,
CC BY 4.0, cite *Landsskogtakseringen, NIBIO*), your own tree list (CSV or xlsx with `tree_id`, `species`,
`dbh` in cm and optionally `height` and `plot_id`; missing heights are estimated; an example is in
`inst/extdata/demo/`), or the measured stems of one or more StanForD 2010 `.hpr` files. For `.hpr` files you
confirm which species group is spruce or pine, and the tab says why any stem was left out.

### 2 Bucking instructions

<img src="man/figures/app-assortments.png" width="100%" alt="Tab 2: bucking instructions A and B with assortments and price matrices">

Bucking instructions A and B, each with their own assortments (limits, lengths, volume rule, flat or matrix price) and
price matrices. Load them from an `.hpr` or `.pin` file or a spreadsheet, or edit them by hand; until then both
hold the standard assortments with illustrative prices. B starts as a copy of A, and differences between the two are highlighted. Instructions A and B can each be downloaded as a spreadsheet or
a `.pin` file, and for `.hpr` stems as an `.hpr` file with the simulated logs.

### 3 Simulation

<img src="man/figures/app-simulator.png" width="100%" alt="Tab 3: comparison of bucking instructions A and B">

Press *Run optimizer* to get the best cutting pattern of every stem under A and under B. The result shows value,
kr per m³, volumes, log counts and length distributions per assortment, and which stems changed pattern. Use it
to test a price list on a forest type (species, maturity class, site class, county, altitude) before it is used.
The results describe the selected trees, not a per-hectare estimate.

### 4 Price tuning

Pick sawlog assortments that have a demand matrix (a target distribution over lengths and diameter classes), for
example from the buyer's `.hpr` or `.pin` file. optBuck adjusts the prices and shows the degree of fit before and
after, the change in value at the original price matrix (a reference, since the tuned prices only steer the bucking) and the new price matrices. *Use tuned prices in bucking instructions B* carries them over.

### 5 Bucking analysis

<img src="man/figures/app-bucking-analysis.png" width="100%" alt="Tab 5: bucking yield index per species and per stem">

Choose an `.hpr` file and press *Run the check*. The harvester's recorded bucking is compared with the best
possible bucking under the file's own products, prices and quality codes. You get the bucking yield index per
species and per stem, the effect of manual cuts, quality defects, top diameter and length distribution, and a
PDF report.

## Using optBuck from R

Every workflow of the app is an exported function; the help page of each has a runnable example on data that
comes with the package.

| Task | Functions |
|------|-----------|
| Bucking instructions (assortments, lengths, prices, targets) | `default_instructions()`, `read_instructions()`, `write_instructions()`, `hpr_instructions()`, `write_pin()` |
| Buck single trees, a tree list, inventory trees or harvester stems | `buck_stem()`, `buck_tree_list()`, `select_nfi()` with `buck_nfi()`, `buck_hpr()` |
| Compare two sets of bucking instructions on the same stems | `compare_instructions()` |
| Tune sawlog prices towards a target distribution | `tune_prices()` |
| Evaluate a harvester's bucking | `bucking_check()` |
| Read and write harvester files | `read_tree_list()`, `read_hpr()`, `read_hpr_stems()`, `read_hpr_logs()`, `hpr_permitted_grades()`, `write_hpr()` |

### Bucking instructions

A set of bucking instructions is a list with the assortment table (`defs`: species, diameter limits, lengths, volume rule, price type)
and the prices (`pm`, one row per diameter and length class, with the target distribution where there is one).

```r
library(optBuck)
f <- system.file("extdata", "example.hpr", package = "optBuck")
demo <- function(name) system.file("extdata", "demo", name, package = "optBuck")

sc <- read_instructions(f)                       # products, prices and targets of a harvester file (or .pin)
a  <- read_instructions(demo("instructions_A.xlsx")) # instructions saved as a spreadsheet
b  <- read_instructions(demo("instructions_B.xlsx"))
p  <- read_instructions(demo("prices_B.xlsx"))   # a price file (.xlsx or .csv) on the standard assortments

b$pm$PriceNOKperM3 <- b$pm$PriceNOKperM3 * 1.02     # edit as any data.frame
write_instructions(b, tempfile(fileext = ".xlsx"))
write_instructions(sc, tempfile(fileext = ".pin"))      # a product instruction for the harvester
```

### Bucking

```r
buck_stem(dbh_cm = c(28, 34), height_m = c(22, 25), species = "spruce", instructions = a)$selected_logs_all

r <- buck_tree_list(demo("tree_list_example.csv"), instructions = a, workers = 1)
r$per_m3_summary

sel <- select_nfi("spruce", maturity_class = 4, site_index = 17, n_plots = 5)   # any subset of the stratum
n <- buck_nfi(sel, instructions = a, workers = 1, cache = FALSE)
n$product_summary

h <- buck_hpr(f, workers = 1)                # the file's own instruction; or instructions = a
write_hpr(h, f, tempfile(fileext = ".hpr"))  # the simulated logs as an .hpr
```

Without `cache = FALSE`, the first inventory run builds the stem profiles of all inventory trees (about 3 minutes,
about 200 MB, in `tools::R_user_dir("optBuck", "cache")` or the folder in `options(optbuck.cache_dir)`).

### Comparing two sets of bucking instructions

```r
x <- compare_instructions(demo("tree_list_example.csv"), a, b, workers = 1)  # or a select_nfi() selection, or an .hpr
x$summary            # logs, value, kr per m3, volumes, sawlog share: A, B, difference
head(x$stems)        # the same per stem
head(x$logs)         # per log: in both, only in A or only in B
x$assortments        # per assortment
```

### Tuning prices

```r
t1 <- tune_prices(f, max_iter = 10, workers = 1)   # the file's instruction, towards its demand matrices
t1$trace[, c("r", "fg", "value_orig")]               # degree of fit and value at the original prices
t1$assortments                                       # before and after, per assortment
write_instructions(t1$instructions, tempfile(fileext = ".xlsx"))
```

### Evaluating a harvester file

```r
k <- bucking_check(f)                        # recorded against best possible bucking
k$key_figures[, c("scope", "stems", "value_rec", "value_opt", "yield")]
```

## Methods in brief

* **Optimiser.** For each stem, dynamic programming (backward induction) over a 10 cm grid finds the log
  sequence with the highest total value. Ties go to fewer logs, then the higher-priority assortment, then the
  longer log. Results do not depend on the number of cores.
* **Stems.** Inventory and tree-list stems are modelled with `taperNOR` (Norwegian taper functions). `.hpr`
  stems use the harvester's measured profile, with positions counted from the felling cut.
* **Estimated profiles.** Some `.hpr` files record logs but no stem profiles. For their stems the profile is
  estimated from the DBH and the log diameters: the tree height is fitted with `taperNOR`, and the profile is then
  calibrated to all diameters (`taperNOR::kublin_nor()`, with the spruce parameters for every species). The profile
  ends at the last log. Results from such stems are labelled; compared with measured profiles, diameters differ by
  about 7 mm (root mean square) and the bucking yield index is about 0.01 lower.
* **Bark.** Limits, price classes and volumes are under bark. `.hpr` stems use the bark function stated in the file
  where it is supported (Swedish Zacco, no deduction, and Skogforsk 2004 for Norway spruce). Otherwise, and for
  inventory and tree-list stems, the Norwegian bark function of `taperNOR` (`barkNOR()`) is used, with the bark
  thickness never below zero.
* **Rules from the file.** Limits, length classes, price diameter class and the price-volume method (for example
  top cylinder, Norwegian mid, StanForD mid) are taken from the product definition, so the price list and the
  volume rule steer the result as they do in the machine.
* **Bucking yield index.** The sum of the value of the harvester's recorded logs divided by the sum of the best
  possible value, over the stems checked. 100 % means the harvester matched the optimum, and the index cannot
  exceed it: besides logs cut at the lower limit of their length class in 10 cm steps, the best possible
  bucking may use any of the harvester's own logs, at its exact position and with its recorded value. The best
  possible bucking uses the same price list, volume rule and diameter as the recorded logs, so the two differ
  only in where the stem was cut. Stems with incomplete or unpriced recorded logs are left out and counted.
  The harvester's own logs need not follow the bucking instructions (for example a diameter limit or a quality
  code). Tab 5 shows how many logs of the best possible bucking break them, and `bucking_check()` marks each one
  (`logs$optimal$recorded_candidate` and `deviates_from`; see `?bucking_check`).
* **Price tuning.** Prices of the selected sawlog assortments are raised or lowered per diameter and length class
  in steps, bucking a sample of the stems (about 1,000 logs) again each time, towards the target share of logs or
  volume. The app and `tune_prices()` run 60 iterations by default (`max_iter`; more take longer); the prices of the iteration with the best fit are rounded to whole NOK and
  evaluated on all stems. Diameter classes with fewer than 20 logs are not steered. The method follows Algorithm 1 in
  Engberg Sundström L, Ene L, Möller JJ, Arlinger J (2025) *Automatgenererade styrprislistor för skördare*, Arbetsrapport
  1234-2025, Skogforsk, without its LP weighting of earlier price lists.

## Citation, licence and contact

* Cite as in [`CITATION.cff`](CITATION.cff), or run `citation("optBuck")`. The citation files name the last
  release; the main branch can hold later changes.
* Code: MIT, copyright NIBIO ([`LICENSE.txt`](LICENSE.txt)). NFI data: CC BY 4.0
  ([`inst/extdata/nfi/LICENSE-data.md`](inst/extdata/nfi/LICENSE-data.md)). Fonts: Inter, SIL Open Font License.
* Funded by SFI SmartForest ([smartforest.no](https://smartforest.no/)), Centre for Research-based Innovation. Developed at NIBIO.
* Contact: Lennart Noordermeer, NIBIO. Questions and errors:
  [GitHub issues](https://github.com/SmartForest-no/optBuck/issues).
