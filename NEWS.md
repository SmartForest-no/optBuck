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

* Price tuning runs 60 iterations by default instead of 30, in the app and in `tune_prices()` (`max_iter`). A
  run takes about twice as long, and the tuned prices can differ from those of 30 iterations; use
  `max_iter = 30` to get the earlier behaviour.
* The app text says "bucking instructions" instead of "scenario"; tab 2 is "Bucking instructions".
