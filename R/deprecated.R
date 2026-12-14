# ==============================================================================
# R/deprecated.R
#
# The exported "scenario" names of optBuck up to 0.4.1, kept as deprecated aliases of the functions
# that now say "instructions". They warn once per call and then call the new function, so existing
# scripts keep working. Remove them in a later release.
# ==============================================================================

.deprecated_fn <- function(old, new) {
  warning(sprintf("`%s()` is deprecated, use `%s()`.", old, new), call. = FALSE)
}

# Used by functions whose argument `scenario` is now `instructions`.
.deprecated_arg <- function(old, new) {
  warning(sprintf("The argument `%s` is deprecated, use `%s`.", old, new), call. = FALSE)
}

#' Deprecated functions
#'
#' These functions were renamed: the bucking instructions that optBuck calls a scenario in its old function
#' names are now called bucking instructions everywhere. The old names still work, give a warning, and
#' call the new functions. The argument `scenario` of [buck_stem()], [buck_tree_list()], [buck_nfi()],
#' [buck_hpr()], [write_pin()] and [write_hpr()] is now `instructions`, and the element `scenario` of
#' the result of [tune_scenario()] is now `instructions` (the old element is still there). The argument
#' `development_class` of [select_nfi()] is now `maturity_class` (hogstklasse); the old name still works and warns.
#'
#' | Old | New |
#' |-----|-----|
#' | `default_scenario()` | [default_instructions()] |
#' | `read_scenario()` | [read_instructions()] |
#' | `write_scenario()` | [write_instructions()] |
#' | `hpr_scenario()` | [hpr_instructions()] |
#' | `compare_scenarios()` | [compare_instructions()] |
#' | `tune_scenario()` | [tune_prices()] |
#'
#' @param ... Passed on to the new function.
#' @param scenario Bucking instructions, as `instructions` of [write_instructions()].
#' @param path Output file, as in [write_instructions()].
#' @param stems,assortments,target,max_iter,species_map,workers,cache As in [tune_prices()].
#' @name optBuck-deprecated
#' @keywords internal
NULL

#' @rdname optBuck-deprecated
#' @export
default_scenario <- function(...) {
  .deprecated_fn("default_scenario", "default_instructions")
  default_instructions(...)
}

#' @rdname optBuck-deprecated
#' @export
read_scenario <- function(...) {
  .deprecated_fn("read_scenario", "read_instructions")
  read_instructions(...)
}

#' @rdname optBuck-deprecated
#' @export
write_scenario <- function(scenario, path) {
  .deprecated_fn("write_scenario", "write_instructions")
  write_instructions(scenario, path)
}

#' @rdname optBuck-deprecated
#' @export
hpr_scenario <- function(...) {
  .deprecated_fn("hpr_scenario", "hpr_instructions")
  hpr_instructions(...)
}

#' @rdname optBuck-deprecated
#' @export
compare_scenarios <- function(...) {
  .deprecated_fn("compare_scenarios", "compare_instructions")
  compare_instructions(...)
}

#' @rdname optBuck-deprecated
#' @export
tune_scenario <- function(stems, scenario = NULL, assortments = NULL, target = c("own", "even", "longer"),
                          max_iter = 60L, species_map = NULL, workers = NULL, cache = TRUE) {
  .deprecated_fn("tune_scenario", "tune_prices")
  res <- tune_prices(stems, instructions = scenario, assortments = assortments, target = target,
                     max_iter = max_iter, species_map = species_map, workers = workers, cache = cache)
  res$scenario <- res$instructions
  res
}
