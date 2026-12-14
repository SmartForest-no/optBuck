# optBuck development plan

Updated 2026-12-07. Current state, decisions and open items. Load-bearing assumptions and design decisions are in
[CLAUDE.md](../../CLAUDE.md); developer notes in [docs/development.md](../development.md); audits in
[audits/README.md](../../audits/README.md).

The full plan with the progress logs of every phase (entries such as "Roadmap 8", "B8" or "0.3.5" that code comments
and CLAUDE.md refer to) is in git: `git show 269d2a5:docs/plans/PLAN.md`.

## Current state

- R package `optBuck` 0.4.1 (tag v0.4.1), `SmartForest-no/optBuck`, MIT, copyright NIBIO.
- Shiny app with the tabs 1 Stem data, 2 Bucking instructions, 3 Simulation, 4 Price tuning, 5 Bucking analysis, Help.
- Every workflow of the app has an exported, documented function (SoftwareX preparation, 2026-12-03/04).
- taperNOR from CRAN (>= 0.2.1); fieldPlot from GitHub.
- Unreleased since v0.4.1: the SoftwareX preparation and the repository cleanup. The citation files name 0.4.1.

## Scope

- A bucking simulator and bucking analysis for Norway spruce and Scots pine, for industry partners: compare and
  improve price matrices and plan bucking. It is not an inventory or estimation tool, and NFI is not emphasised.
- Stem sources: NFI data (all plots of a stratum), uploaded tree lists, stems of .hpr files.
- Results describe the selected trees only. No per-ha, plot-level or stratum outputs.
- Values are NOK per m³ of commercial solid volume under bark (definition in CLAUDE.md).
- Deployment target: a NIBIO Linux server with many cores.

## Working rules

- Work on a branch off main. Plan first and show the plan before editing; merge and push when Lennart says so.
- Run the affected audits during the work and the full suite (`Rscript audits/run_audits.R`) before a merge;
  `audits/performance_check.R` must match the stored baselines.
- Never weaken or delete an audit check without a decision; never regenerate the baselines in `audits/baselines/`.
- Private files (`C:/optbuck_private/`) are read in place, never copied into the repository or named in it.
- Every user-facing text is in `translations.csv` in English and Norwegian (bokmål); plain UI.
- Where a convention is undecided, follow optBuck's earlier package unless it conflicts with a recorded decision.
- Commits are made as Lennart, without AI attribution (CLAUDE.md, "Commits").

## Decisions

Design and modelling decisions are the "Accepted assumptions" table of CLAUDE.md. Decisions about the repository and
the project that are not in it:

| Date | Decision |
|---|---|
| 2026-11-10 | History rewritten once: real harvester files, workspace images, the Oracle alias and user name, private names and AI attribution removed; the earlier package's history joined |
| 2026-11-16, reversed 11-19 | Files with logs but no stem profile get **estimated** profiles, labelled as such (docs/profile-estimation.md) |
| 2026-11-23 | NEWS.md removed |
| 2026-12-02 | The example file and every test fixture are fully synthetic |
| 2026-12-03 | The default price matrices are labelled illustrative; the price spreadsheets may be public |
| 2026-12-07 | NFI plot codes and tree numbers are **not sensitive**; only exact plot coordinates are, and none are in the repository. No history rewrite for the former regression outputs |
| 2026-12-07 | Repository cleanup: the frozen prototype and its checks removed; audit results (`outputs/`) no longer tracked; data preparation in `data-raw/`, checks in `audits/`; this plan shortened (CLAUDE.md to follow) |

## Releases

| Version | Date | Content |
|---|---|---|
| 0.3.0 | 2026-11-06 | The repository becomes the installable package; tab 5 bucking analysis (merge with the earlier package) |
| 0.3.1–0.3.3 | 11-10/11 | Reader fixes, used-products rule, price volume by the file's method, assortment source from tab 1, flat price keeps the structure, .hpr download in tab 2 |
| 0.3.4–0.3.6 | 11-11/16 | The harvester's own bark function (Zacco, Skogforsk 2004 spruce), John Deere reader hang |
| 0.4.0 | 2026-11-23 | Estimated stem profiles, grade positions in dm |
| 0.4.1 | 2026-12-03 | Synthetic example file and fixtures |

Before 0.3.0 (2026-07 to 11): the prototype, then the app in phases: under-bark diameters and the DP, scenarios A and
B, tree lists, .hpr and .pin import and export, Norwegian language, stem grades, demand matrices, price tuning.

## Open items

### Release and paper

- Version bump, tag and updated citation files for the unreleased changes.
- SoftwareX paper (JOSS was the earlier target).
- `R CMD check --as-cran` has one warning while fieldPlot comes from GitHub (`Remotes`).
- Shorten CLAUDE.md (separate task).
- Whether NMBU claims rights to code of the earlier package (the MIT licence assumes not); the fork of the old repository.

### Features (not scheduled)

- Deployment on the NIBIO server: price tuning runs in the main R process and blocks it for minutes, so a multi-user
  server needs a separate process or a queue. Set `optbuck.workers` so that processes × workers <= cores. A large
  .hpr comparison (11,650 stems, 15 workers) peaks at about 2.3 GB in the workers plus 0.4 GB in the main process.
- Stem profile import (CSV/xlsx: `tree_id`, `species`, `height`, `diameter` over bark, optional `plot_id`): no
  taperNOR, DBH read at 1.3 m, local diameter increases allowed, unit errors warned, never converted silently.
- Grade mapping per scenario (stem grade numbers to product grade numbers), so stems and assortments of different
  jobs can be combined.
- Distribution bucking as a stand-level LP against a target log distribution (today: price tuning).
- Bucking analysis: cut lengths at any cm within a length class; thresholds for a traffic-light yield index; compare
  the harvester's instruction with a reference .pin; control-measured stems (.hqc); statistics on forced cuts.
- Exact millimetre price classes in the engine instead of whole-cm rows.
- App overhead on large runs: about 20 s of a 57 s default-stratum comparison is outside the backend.
- Sensitivity of cutting patterns and NOK/m³ to price changes (undecided).

### Questions for others

- taperNOR authors: negative pine bark near the top (the B >= 0 floor is provisional), and `kublin_nor()` parameters
  by species.
- fieldPlot (Lennart's package): loop over the species present, error handling around the `fitHD()` fallback, a
  working timeout, a species curve for plots without heights.
- Skogforsk 2004 pine bark does not reproduce the recorded diameters (sd 0.8–1.3 mm); pine stays on barkNOR.
- The `Top` price volume was 6–8 % under the harvester's before the file's bark function was used; check again if a
  file without a supported bark function shows it.
- To review: the Help-tab definitions (salgbart volum, oppgjørsvolum, stammekvaliteter) were drafted from the code.
- To confirm: the possible-broken-top rule hits 9.7 % of file5's stems, which are kept and flagged.

## Known limitations

- Simulation and tuning work at whole-cm diameter classes; source classes without a whole-cm row are exported
  unchanged but not simulated separately.
- The assortment type chosen by the user is not written to .pin/.hpr exports.
- "Top cylinder" is exported as "Top"; StanForD prices and shares are whole numbers.
- With several .hpr files, grade numbers are assumed comparable across files.
- Under-bark stem profiles and multi-tree stems in .hpr files are not used.
