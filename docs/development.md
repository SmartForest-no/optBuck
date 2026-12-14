# optBuck (the R package optBuck) development notes

These notes are for developers working on optBuck. The partner-facing overview
is in [README.md](../README.md). AI-assistant context (domain terms,
load-bearing assumptions, data-privacy rules) is in [CLAUDE.md](../CLAUDE.md).
The current state and open items are in [docs/plans/PLAN.md](plans/PLAN.md), the audits in
[audits/README.md](../audits/README.md).

optBuck was called **nfiBuck** until the 2026-10 rename. The GitHub repository is `SmartForest-no/optBuck` (its
history joins the history of the earlier optBuck package); the local folder can be renamed freely.

The 31 dm sawlog price gap of the default prices was filled by interpolation (2026-08-03); those rows are flagged
`PriceSource = "Interpolated"`. The default prices are illustrative.

---

## Repository layout

The repository is the R package `optBuck` plus three development folders. `.Rbuildignore` keeps the development
folders out of the package. Check the package with `R CMD build .` and `R CMD check --as-cran optBuck_*.tar.gz`.

```
R/                          The package; one file per subject, the header of each says what it holds
  api.R, api_workflows.R    The exported functions with their help
  run_bucking.R             Backend runners and jobs (prepare -> buck -> finish)
  helpers_*.R               Optimiser, candidates, volumes, valuation, bark, taper, products, price matrices,
                            price tuning, comparison, result tables, tree lists, heights, NFI selection and cache,
                            .hpr/.pin reading, .hpr stems, logs and estimated profiles, bucking check,
                            .hpr and .pin export, translations, workers, paths
inst/app/                   Shiny app, files sourced explicitly by app.R
  app.R                     Entry point
  setup.R, theme.R          Data and constants; design tokens and theme
  app_ui.R, app_server.R    UI (tabs 1 to 5 and Help); stems, simulation and results
  server_scenarios.R        Tab 2 (scenarios A and B)
  tuning.R, check.R, check_report.R, help.R   Tabs 4 and 5, the PDF report, Help
  helpers_ui.R, helpers_validation.R, helpers_upload.R, helpers_jobs.R
  www/                      CSS, JavaScript, icon, logo, fonts
inst/extdata/
  inputs/                   Default products, lengths and prices, translations.csv, synthetic test fixtures
  nfi/                      Sanitized NFI tables (CC BY 4.0) and the sanitization manifest
  demo/                     Demo scenario and price files and a tree list
  example.hpr               Synthetic example file
man/, tests/testthat/       Help pages (roxygen2) and unit tests
data-raw/                   How the shipped data files are made (data-raw/README.md)
audits/                     End-to-end checks and their baselines (audits/README.md)
docs/                       These notes, the plan, method notes
```

Local only, ignored by git: `outputs/` (audit results, logs, the NFI profile cache), `data_processed/` (private NFI
data), `logs/`, credentials and `.Renviron`.

---

## Project root

No path is hardcoded. Installed use needs no setting: read-only files come from `system.file()`, writable files go
to `tools::R_user_dir()` or `tempdir()`. In development `get_root_dir()` (`R/helpers_paths.R`) takes `OPTBUCK_ROOT`,
the option `optbuck.root`, the package folder, or walks up from the working directory. Audits carry a small inline
root finder that looks for `R/helpers_paths.R` and then call `pkgload::load_all()`.

---

## App appearance

The look is option 3 "Combination" (restyle,
2026-10-16; it replaced the ForestSens-like "Forest & sand" look and its
stripe). Since 2026-10-19 the page is light grey `#F3F4F3` (`--optbuck-page`)
behind white cards: Scenario A and B, the Simulation sidebar (a card of its
own) and the results card (`--optbuck-surface`; bs_theme `bg` stays white,
because Bootstrap's cards take their background from it). The navbar is
white with a hairline `#E6E6E6` rule, the
navbar tabs are grey with a black active tab, and cards have a 1 px border
and no shadow. Section labels are small uppercase grey, and forest green
`#00564b` (`OPTBUCK_GREEN`, one constant; was `#3F6E58` until 2026-11-09) is the only strong colour (primary buttons, focus, progress, the
result tabs' underline). Secondary buttons are `#EEF0EF`, inputs `#F3F4F3`.
Table headers are grey-green (`#6A726E` on `#F7F8F7`), A/B differences
a pale green derived from the green, and the summary boxes `#F7F8F7` without a border.
Audit 17 check 6 reads these colours back from the browser.
Everything is our own: colours
are the tokens in `inst/app/theme.R` (`OPTBUCK_TOKENS`, `OPTBUCK_CHART`), component
styles are in `inst/app/www/optbuck.css`, and building blocks are in
`inst/app/helpers_ui.R`. No inline colours in `app_ui.R` / `app_server.R`, and no
Oracle or ForestSens assets.

- Fonts are self-hosted from `inst/app/www/fonts/` (no Google Fonts request at
  runtime): Inter for the UI (SIL OFL 1.1; keep the licence file
  next to the font files). The ggplot2 figures use Inter's .ttf files
  (fontsource latin subset, 400 and 600), registered with
  `systemfonts::register_font()` in `inst/app/theme.R`; Shiny draws plots with
  ragg, which picks them up (falls back to sans without them).
- Chart colours were checked with the dataviz palette validator (headless
  Chrome, all pairs, white surface; 2026-10-16). The requested pulpwood
  `#C9A97A` and waste `#B9BFBC` failed (normal-vision dE 8.7, floor 15), so
  they were shifted slightly. The result is sawlog the green (`#00564b` since 2026-11-09), pulpwood
  sand `#C09A66` (since 2026-11-09 the pine colour `#c0704a`, `OPTBUCK_PINE`), waste grey `#CBD0CD` and custom assortments charcoal
  `#3A3836`: worst CVD dE 15.5, worst normal-vision dE 16.5. Scenario A is
  green and B sand `#C09A66` (since 2026-11-09 the pine colour; CVD dE 17.9 was for the sand). The delta chart uses a neutral
  grey because the sign is shown by bar direction. Log labels are dark on
  sand and grey.
- Figures (2026-10-19): ggplot2 with `theme_optbuck()` (Inter, white
  background, light grid). Height density per species in the Trees card
  (spruce `#00564b`, pine `#c0704a` since 2026-11-09; before `#3F6E58` and `#C9A97A` at CVD dE 22.2, normal dE 27.1). Since
  2026-10-22 the DBH density and the two Selected-logs bar figures are
  replaced by the result tables (below): the DBH-class figure (trees and
  NOK/m³ per class, same species colours, A solid / B dashed) and the log
  tally table.
- Result tables: `R/helpers_result_tables.R` (pure functions on a run's selected
  logs and trees; audit 27).
- Audit 17 saves its screenshots to `outputs/app_smoke/review/audit17/`.

## Languages (Norsk / English; roadmap Phase 1, 2026-10-27)

The app starts in Norsk (bokmål); the navbar switch changes to English
without a reload, and the browser remembers the choice (localStorage
`optbuck.lang`; `?lang=en` in the URL forces a language). Every text is in
one table, `inst/extdata/inputs/i18n/translations.csv` (`id, kind, en, no, note`):

- **ui**: app text, looked up by id. Static UI uses `t_(id, ...)`
  (`inst/app/helpers_ui.R`): a span carrying the id, swapped by `www/optbuck.js`
  from the JSON of both languages in the page head. The server uses
  `tr(id, ..., lang = lang())`, so its outputs re-render on a switch.
- **msg**: backend message templates, matched by their English text (the
  `sprintf` format as in the code). The backend stays English, so scripts,
  audits and baselines see exactly the text they saw before; the app
  translates when it shows a message (`tr_msg()`): exact match, then
  templates (most specific first), with captured arguments translated in
  turn (reasons, lists, "name: message" pairs) and numbers in the
  language's format. Unmatched text stays English and is recorded
  (`i18n_misses()`; audit 28 check 5 requires none).
- **value**: data values shown to users ("spruce", "Sawlog", "Top
  cylinder", "Total", stage names), translated exactly by `tr_value()`.

To add a text: add a row (both languages, same placeholders in the same
order; `%1$s` is allowed in `no`), use its id in the code, and run audit 28.
To add a backend message that users see: write it in English as usual and
add a `msg` row with the same format string. Audit 28 check 3 fails on a
prose-like string literal in `app/*.R` that is not in the table.

Downloads: result tables follow the language (file names, column names,
values; Norsk CSVs with `;`, a decimal comma and a UTF-8 BOM,
`write_download_csv()`; the tally xlsx through `log_tally_xlsx(lang =)`).
Exchange files keep their machine format in both languages: the scenario
xlsx, price files and the tree-list template (only their file names are
translated), so a file saved in one language loads in the other. Numbers
on screen: Norsk shows a decimal comma and a space as thousands separator
(`fmt_num()`; reactable cells drawn from the numeric value, so sorting
stays numeric; the price grid with numbro's nb-NO culture, which also reads
a typed "430,5"; the altitude slider via ion.rangeSlider).

Not translated: names (optBuck, taperNOR, fieldPlot, FinnHoyde, StanForD),
units, user data (assortment and product names, county names), and
unexpected R errors passed through. Base assortment names (Sawlog,
Pulpwood, Waste) are shown translated; saving the edit form with the shown
name unchanged keeps the stored name, so the key stays.

## Performance

The Performance phase (2026-10-13) changed how the backend computes, not
what: every result equals main before the phase (audit 22 check 5; baseline
`audits/baselines/baseline_main_3fa0a9d_newids.rds`, never regenerated).

**Where the time went (main, 1000 trees, one core).** 47.5 s in the per-tree
loop: candidate generation 40 % (19 ms/tree), DP 32 % (15 ms/tree), data.frame
subsetting for the eligibility filter and DP input 16 %, pricing 8 %.
taperNOR took 1.7 s and profile conversion 3.8 s (quadratic: one scan of the
profile table per tree). About 12,800 candidates per tree, 11,700 of them
eligible, for 3.3 selected logs.

**What changed.**

- `profiles_to_profile_vectors()` splits the table once (3.5 s → 0.06 s).
- Bucking core on plain vectors (`R/helpers_bucking_core.R`):
  - product parameters per species built once per run;
  - candidates generated with `rep()`, diameters read from the 10 cm grid, only usable candidates kept, with five columns;
  - pricing through `.price_vectors()`, the engine of `lookup_prices()`;
  - the DP on vectors (`.dp_select()`; `.optimize_dp_fast()` wraps it);
  - result rows built only for the selected logs.
- Comparisons: the runners take `scenario = list(price_matrix_path, products, length_classes)`. Both runs are priced from one candidate pass for the union of their products, and the scenario's result is returned as `$scenario`. Runs whose shared products are defined differently get separate passes. There is no cache between runs.
- Runners are prepare → buck → finish jobs (`prepare_*_job()`, `buck_job()`, `finish_job()`). Trees are bucked in `treid` order.
- Workers (`R/helpers_parallel.R`):
  - `future` multisession (PSOCK, no forking: Windows and Linux).
  - Trees are split into contiguous chunks and combined in chunk order, so results do not depend on the number of workers or the chunking.
  - Each chunk gets the bucking core as one environment (helper files, `helpers_utils.R` first, sourced with parent `package:stats`), so workers need no setup.
  - taperNOR for tree lists is chunked the same way.
- App (`inst/app/helpers_jobs.R`):
  - a run is a promise chain run by a `shiny::ExtendedTask`, with progress per chunk;
  - Run is disabled while a task runs;
  - futures are queued and polled with `later`, because `promises::future_promise()` 1.3.2 calls the plan function directly, which future ≥ 1.40 rejects.

**Options.**

| Option | Default | Meaning |
|--------|---------|---------|
| `optbuck.workers` | `parallel::detectCores() - 1` | Parallel workers. 1 runs in the calling process without `future`. |
| `optbuck.chunk_size` | `max(25, ceiling(n / (4 × workers)))` | Trees per chunk |
| `optbuck.cache_dir` | `tools::R_user_dir("optBuck", "cache")`, in development `outputs/app_cache/` when it exists | Folder of the NFI stem profile cache. The spelling `optBuck.cache_dir` is deprecated |

The `cores − 1` default assumes **one** R process on the machine. On a
multi-user server with several R processes (e.g. several app processes, or
an app plus batch jobs), set `optbuck.workers` so that processes × workers ≤
cores. One app process starts its workers once (`inst/app/setup.R`) and shares
them between its sessions.

**Benchmarks** (remote desktop: Windows
Server 2022, 16 cores, R 4.5.1, 2026-10-13). Synthetic tree lists, wall-clock
seconds of `run_tree_list_bucking()` including taperNOR, warm workers; single
run at the default 2021 prices, comparison with a changed scenario matrix.
Starting the pool takes 1.3–1.7 s, once per R process.

| Trees | Mode | 1 worker | 4 workers | 15 workers |
|------:|------|---------:|----------:|-----------:|
| 100 | single run | 1.6 | 0.8 | 0.8 |
| 100 | comparison | 2.5 | 1.1 | 1.1 |
| 1000 | single run | 14.9 | 5.3 | 3.4 |
| 1000 | comparison | 22.5 | 8.2 | 4.4 |
| 5000 | single run | 73.5 | 25.4 | 11.2 |
| 5000 | comparison | 111.3 | 38.4 | 15.8 |

For reference, main before the phase: 1000 trees about 51–56 s for a run
and about 110 s for a comparison (two runs), on one core.

---

## Data pipeline

```
Oracle (SKOG.NORGE_TRE_2024_V, SKOG.NORGE_FLA_2024_V)
  └─ data-raw/nfi/01_extract.R          -> data_processed/   (private, local)
       └─ data-raw/nfi/02_sanitize.R    -> inst/extdata/nfi/ (sanitized, committed; read by the app)
            └─ 03_permute_tree_ids.R, 04_permute_plot_ids.R  (run once)
                 └─ build_nfi_cache() or the first NFI run    -> the stem profile cache
```

- Oracle access uses a keyring entry (service and user names are placeholders `ORACLE_SERVICE` / `ORACLE_USER` in
  `01_extract.R`; set the real ones locally, never commit them; audit 14 checks the placeholders).
- Sanitization replaces the original `plot_id` with a synthetic `plot_id_github`. See
  `inst/extdata/nfi/sanitization_manifest.txt`. NFI plot codes and tree numbers are not sensitive; exact plot
  coordinates are, and none are in the repository.
- Re-running the preparation rewrites the committed data. Do it only deliberately, and run the audits afterwards.
- Data-privacy rules, including the one authorised coordinate-export exception, are in
  [CLAUDE.md](../CLAUDE.md#data-privacy--read-before-touching-plotcoordinate-data).

### Which NFI trees a run bucks

One function decides it, `select_nfi_trees()` in
`R/helpers_tree_selection.R`. `prepare_sampled_job()` calls it, and so do
the app's live tree counts, so the sidebar box always counts exactly the
trees the run will buck (audit 17 check 4e). Don't reimplement it.

- **Only spruce and pine exist in the data.** Data preparation
  (`data-raw/nfi/01_extract.R`) maps `treslag`
  to `species_group` and keeps only spruce and pine; broadleaves and other
  species are dropped before sanitization. They are never counted or bucked.
- **Plots are selected by tree species, not by dominant species.** The
  stratum filter (maturity class, site class, county, altitude) is applied to the
  trees of the chosen species group; a plot is eligible if it has at least
  one such tree. There is no dominant-species rule.
- **Only trees of the chosen species are bucked.** With "Spruce", the pine
  on the same plots is left out; "Spruce and pine" bucks both.
- **Trees need DBH ≥ 5 cm and height ≥ 4.5 m** (`NFI_MIN_DBH_CM`,
  `NFI_MIN_HEIGHT_M`; height = `beregnet_hoyde` / 10), the taperNOR
  validity filter. It is applied after plot selection, so a plot stays
  counted even if all its trees fail it.
- The app uses all eligible plots (`all_plots = TRUE`); scripts and audits
  can sample `n_plots` complete plots instead (seed 42).
- **Altitude (`hoh`, m a.s.l.)** is a plot attribute (one value per plot,
  integer, recorded to 5 m), already in the sanitized data; no Oracle
  extraction or preparation script was changed for it. The sidebar slider
  covers 0–1,100 m (`HOH_RANGE` in `inst/app/setup.R`: all HKL 3–5 plots, 0–1,080
  m, rounded out to the 50 m step). At the full range `build_run_params()`
  sends no bounds (`selected_hoh()`), so the params are identical to those
  without the filter; a narrowed range sends inclusive `hoh_min`/`hoh_max`,
  and `select_nfi_trees()` then also excludes plots with missing altitude.
  No plot has missing altitude (0 of 6,348 sanitized plots, 0 of 10,495 in
  the raw extract; script 00 would drop them), so that rule is defensive.

Default stratum (HKL 4, bonitet 11/14/17, all counties):

| Species group | Plots | Trees before the DBH/height filter | Trees bucked |
|---|---|---|---|
| Spruce | 655 | 12,508 | 12,427 |
| Pine | 477 | 4,197 | 4,166 |
| Spruce and pine | 801 | 16,705 | 16,593 (12,427 spruce, 4,166 pine) |

655 plots have spruce, 477 have pine and 331 have both, so "Spruce and
pine" adds 146 pine-only plots to the spruce plots.

Altitude of the default stratum's plots (m a.s.l.; 2026-10-20):

| Species group | Min | 5% | 25% | Median | 75% | 95% | Max |
|---|---|---|---|---|---|---|---|
| Spruce (655 plots) | 10 | 54 | 188 | 320 | 473 | 680 | 910 |
| Spruce and pine (801 plots) | 5 | 50 | 170 | 305 | 465 | 690 | 910 |

Spruce plots per 100 m band from 0 m: 63, 109, 117, 128, 103, 68, 38, 16,
11, 2. The band 200–400 m keeps 301 of the 801 "Spruce and pine" plots
(6,571 trees; audit 17 check 4f).
