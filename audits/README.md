# Audits

End-to-end checks of optBuck, in addition to the unit tests in `tests/testthat/`. Not part of the installed package.

```
Rscript audits/run_audits.R                 # everything: every audit from 14 up and the performance check
Rscript audits/run_audits.R 16 20 perf      # a few (numbers, ranges 14-20, names)
Rscript audits/run_audits.R --jobs 4        # processes at a time (default 3)
Rscript audits/run_audits.R --17-last       # audit 17 alone at the end
```

Run from the repository root (or set `OPTBUCK_ROOT`). Each audit writes a CSV and a text log under `outputs/` (local,
ignored by git) and ends with PASS, ACCEPTED WITH REVIEW or FAIL; the runner prints one line per item and exits with
status 1 on any FAIL. Logs of a run: `outputs/audit_runs/`. A full run takes about 25 minutes. Run the affected
audits during the work and the full suite before a merge.

## What is here

| File | Content |
|---|---|
| `audit_NN_*.R` | The audits; each script's header lists its checks |
| `run_audits.R` | The runner |
| `performance_check.R` | Every case of `performance_cases.R` must match the stored baseline |
| `performance_cases.R`, `performance_tree_lists.R` | The run cases and synthetic tree lists, shared with the audits |
| `baselines/` | Stored results of earlier code (audits 20 and 22, the performance check). **Never regenerate them** |
| `verify_r3.R` | The comparison with the earlier package's saved output (audit 37) |
| `helpers_*.R` | Shared helpers |

## The audits

| Audit | Checks |
|---|---|
| 14 | Default products, lengths and prices; price-matrix helpers |
| 16 | The sampled-plot backend on the NFI data |
| 17 | The app in a headless browser, both languages |
| 18 | Bark model and commercial volume |
| 19 | Tie-breaking in the optimiser; price scenario helpers |
| 20 | Assortments and price-volume methods |
| 21 | Tree lists and height imputation |
| 22 | Results do not depend on workers or chunking and equal the baseline |
| 23, 24 | Assortment table; scenarios A and B and the demo files |
| 25, 26 | `.hpr` import; `.hpr` stems |
| 27 | Result tables |
| 28 | Translations |
| 29 | Price editing in the app |
| 30 | Stem grades |
| 31, 32, 35 | `.hpr` export; `.pin` import and export; StanForD schema validity |
| 33, 34 | Price tuning; demand matrices |
| 36, 37, 38 | Bucking analysis: results, comparison with the earlier package, texts |
| 39 | Tool name and paths |
| 40 | Install gate: a fresh library and working directory |
| 41 | The example file and fixtures are synthetic and reproduced byte for byte |

## What they need

- R packages: the package's Imports, plus `pkgload`, `processx`, `shinytest2`, `chromote`, `testthat`, `zip`.
- Chrome for audits 17, 29 and 40 (`chromote::find_chrome()`, or `CHROMOTE_CHROME`).
- The NFI stem profile cache. It is built on first use; to build it in advance, `optBuck::build_nfi_cache()`. A folder
  `outputs/app_cache/taper_profiles_by_plot_block_github/` is used when it exists.
- Some checks read the owner's private files and the StanForD XSD in `C:/optbuck_private/`. Without them they are
  recorded as REVIEW, not FAIL.

## Browser audits

Audits 17 and 29 start their own headless Chrome with a private, throw-away profile (`audit_browser_start()` in
`helpers_audit.R`) and close it on every exit path; they never kill Chrome by name. A missing screenshot fails audit
17 (check 22). Screenshots go to `outputs/app_smoke/review/`. The runner reports orphaned headless Chromes from
earlier runs but never kills them. Each process gets `OPTBUCK_WORKERS` workers, so that parallel audits do not
oversubscribe the cores.
