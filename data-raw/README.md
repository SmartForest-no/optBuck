# data-raw: how the shipped data files are made

Nothing here is part of the installed package. Run the scripts from the repository root.

## Example and test files (all synthetic)

Every `.hpr` and `.pin` file in the package is made by one of two scripts. Neither reads a real harvester file,
and no value in these files is taken from one. Private files may only be used to check the results (realistic
summary statistics, nothing alike).

```
Rscript data-raw/make_example_hpr.R       # inst/extdata/example.hpr (the user-facing example)
Rscript data-raw/make_test_fixtures.R     # all of inst/extdata/inputs/test_fixtures/ (one section per file)
Rscript data-raw/make_demo_files.R        # inst/extdata/demo/, from the default products and prices
Rscript data-raw/readme_screenshots.R     # man/figures/, from the example file (needs Chrome)
```

Audit 41 rebuilds the example and the fixtures and compares them byte for byte. Change a file only through its
script. `.gitattributes` keeps the line endings.

## NFI tables (`nfi/`)

The sanitized tables in `inst/extdata/nfi/` (CC BY 4.0). The first step needs access to the NFI database.

| Script | Does |
|---|---|
| `nfi/01_extract.R` | extracts trees and plots into `data_processed/` (private, ignored by git) |
| `nfi/02_sanitize.R` | writes `inst/extdata/nfi/` without coordinates, with synthetic plot IDs |
| `nfi/03_permute_tree_ids.R` | drops unused columns, permutes the tree numbers (run once) |
| `nfi/04_permute_plot_ids.R` | permutes the plot IDs (run once) |

## Price sources (`prices/`)

The spreadsheets behind the default price matrices in `inst/extdata/inputs/price_matrices/` (illustrative prices).
