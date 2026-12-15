# optBuck

optBuck is an R package and Shiny app for bucking simulation. For each stem it finds the cutting pattern with the highest value under a given set of bucking instructions (assortments, prices and demand matrices). It reads and writes StanForD 2010 files (`.hpr`, `.pin`) and currently supports Norway spruce and Scots pine.

With optBuck you can

- compare two sets of bucking instructions on the same stems,
- adjust sawlog prices so that bucking follows a demand matrix, and
- compare the bucking recorded in a harvester file with the optimal bucking of the same stems.

Stems can come from the Norwegian national forest inventory (NFI), your own tree list, or harvester production files (`.hpr`).

## Installation

```r
install.packages("remotes")
remotes::install_github("SmartForest-no/optBuck")
```

## Web application

```r
optBuck::run_app()
```

The app has five tabs: stem data, bucking instructions, simulation, price tuning and bucking analysis. To try it, choose .hpr stems in the first tab and then *Use the example file*. The example file is synthetic: its stems, assortments and prices are invented.

The default price matrices are for illustration only and are not the prices of any buyer. Load your own bucking instructions for real comparisons.

## Example

```r
library(optBuck)
demo <- function(f) system.file("extdata", "demo", f, package = "optBuck")
hpr  <- system.file("extdata", "example.hpr", package = "optBuck")

# Compare two sets of bucking instructions on NFI trees
nfi <- select_nfi(species = "spruce", maturity_class = 5, site_index = 17)
ab  <- compare_instructions(nfi, read_instructions(demo("instructions_A.xlsx")),
                            read_instructions(demo("instructions_B.xlsx")))
ab$summary

# Adjust sawlog prices toward the demand matrices in a harvester file
tuned <- tune_prices(read_hpr_stems(hpr), read_instructions(hpr), target = "own")
write_instructions(tuned$instructions, "tuned.pin")

# Compare the recorded bucking with the optimal bucking
chk <- bucking_check(hpr)
chk$key_figures
```

Each exported function has a help page with an example, for instance `?buck_tree_list` or `?bucking_check`.

## Citation

If you use optBuck, please cite it as given by `citation("optBuck")`.

## Licence

The code is released under the MIT licence. The bundled NFI data are licensed under CC BY 4.0 (cite *Landsskogtakseringen, NIBIO*).

optBuck was developed with AI assistance (Claude Code). The code is reviewed, tested and maintained by the author.

## Contact

Lennart Noordermeer, NIBIO. Please report problems via GitHub issues.

Developed at NIBIO with funding from SFI SmartForest.
