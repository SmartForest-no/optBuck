# optBuck 0.4.1.9000

## Renamed: "scenario" is now "bucking instructions"

The app already says "bucking instructions" (Norwegian: "apteringsinstruks"). The exported functions now do too.

| Old | New |
|-----|-----|
| `default_scenario()` | `default_instructions()` |
| `read_scenario()` | `read_instructions()` |
| `write_scenario()` | `write_instructions()` |
| `hpr_scenario()` | `hpr_instructions()` |
| `compare_scenarios()` | `compare_instructions()` |
| `tune_scenario()` | `tune_prices()` |

* The argument `scenario` of `buck_stem()`, `buck_tree_list()`, `buck_nfi()`, `buck_hpr()`, `write_pin()`,
  `write_hpr()` and `write_instructions()` is now `instructions`, and so is the argument of `tune_prices()`.
* The element `scenario` of the result of `tune_prices()` is now `instructions`.
* The demo files `scenario_A.xlsx` and `scenario_B.xlsx` are now `instructions_A.xlsx` and
  `instructions_B.xlsx`.
* **Deprecated aliases:** the old function names still work. They warn and call the new functions;
  `tune_scenario()` also still returns its result as `$scenario`. Calls that name the old argument
  (`scenario = `) in `buck_stem()`, `buck_tree_list()`, `buck_nfi()`, `buck_hpr()`, `write_pin()` and
  `write_hpr()` still work with a warning. The aliases will be removed in a later release.
* The column `in_scenario` of `compare_instructions()$logs` is now `instructions`; the values are unchanged
  ("A only", "B only", "both").
* The file format of the spreadsheets is unchanged (sheet names are unchanged, so older files still read).

## Other changes

* The app and the backend no longer fail with "cannot open the connection" when R's session temp folder has
  been removed while they run: the folder is recreated before each upload, run and report, and by each parallel
  worker before it bucks a chunk.
* Price tuning (`tune_prices()`, tab 4 and the help page) cites its method: Algorithm 1 in Engberg Sundström L,
  Ene L, Möller JJ, Arlinger J (2025) Automatgenererade styrprislistor för skördare, Arbetsrapport 1234-2025,
  Skogforsk, without its LP weighting of earlier price lists. The method itself is unchanged.

* App tabs are renamed: "1 Stems" is "1 Stem data" (Norwegian "1 Stammedata") and "3 Simulator" is "3 Simulation"
  ("3 Simulering"). Tab 2 stays "Bucking instructions" ("Apteringsinstruks"), tabs 4 and 5 are unchanged.
* "Maturity class" (hogstklasse) is used everywhere instead of "development class", and the English label of
  class 5 is "HKL 5 - mature forest". The argument `development_class` of `select_nfi()` is now `maturity_class`;
  the old name still works and warns. The selection is unchanged.

* Bucking analysis (`bucking_check()` and tab 5): the harvester's recorded logs are also candidates of the best
  possible bucking, at their exact positions and with their recorded value. The bucking yield index can no
  longer exceed 100 % for any stem; the best possible value is the same or slightly higher than before.
  Simulations and price tuning are unchanged.
* The harvester's own logs in the best possible bucking need not follow the bucking instructions. The result
  of `bucking_check()` records this: `logs$optimal` has the columns `recorded_candidate` and `deviates_from`,
  `stems` has `n_opt_recorded` and `n_opt_deviating`, and `deviations` has the totals. Tab 5 and its PDF report
  show the number of logs and stems that deviate, by instruction.
* Price tuning runs 60 iterations by default instead of 30, in the app and in `tune_prices()` (`max_iter`). A
  run takes about twice as long, and the tuned prices can differ from those of 30 iterations; use
  `max_iter = 30` to get the earlier behaviour.
* The app text says "bucking instructions" instead of "scenario"; tab 2 is "Bucking instructions".
