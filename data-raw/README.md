# data-raw: generators of the shipped example and test files

Every `.hpr` and `.pin` file in the package is synthetic and made by a script in this folder. No script reads a
real harvester file, and no value in these files is taken from one. Private files may only be used to check the
results (realistic summary statistics, nothing alike).

```
Rscript data-raw/make_example_hpr.R       # inst/extdata/example.hpr (the user-facing example)
Rscript data-raw/make_test_fixtures.R     # all of inst/extdata/inputs/test_fixtures/
```

Audit 41 rebuilds the example and the fixtures and compares them byte for byte. Change a file only through its
generator. `.gitattributes` keeps the line endings.

| Generator | Fixture(s) in `inst/extdata/inputs/test_fixtures/` | Purpose |
|---|---|---|
| `make_hpr_test_fixture.R` | `hpr_example_synthetic.hpr` | base file: invented species groups, products and stems (import, stem reader, export, translations) |
| `make_hpr_check_fixture.R` | `hpr_check_synthetic.hpr` | stems with recorded logs (bucking check) |
| `make_hpr_grades_fixture.R` | `hpr_grades_synthetic.hpr` | stem grades |
| `make_hpr_gradeunit_fixture.R` | `hpr_gradeunit_{cm,dm,dm_version}.hpr` | grade positions in cm or dm (seed 7). The version string `TimbermaticH 1.27.17` is the trigger the reader knows |
| `make_hpr_tuning_fixture.R` | `hpr_tuning_synthetic.hpr` | 120 spruce stems for price tuning |
| `make_reader_fixtures.R` | `hpr_cp1252_synthetic.hpr`, `hpr_marker_synthetic.hpr` | a windows-1252 byte in a file declared UTF-8; the text `<U+FEFF>` before the XML declaration |
| `make_hpr_logsonly_fixture.R` | `hpr_logsonly_synthetic.hpr` | recorded logs but no stem profiles |
| `make_distribution_fixture.R` | `distribution_synthetic.{hpr,pin}` | demand matrices |
| `make_pin_test_fixture.R` | `pin_{minimal,full}_synthetic.pin` | the two `.pin` layouts |

Definitions-only files are made on the fly by the tests from the base fixture.

`inst/extdata/demo/` is made by `scripts/make_demo_files.R` from the package's default products and prices.
