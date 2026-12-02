# ==============================================================================
# data-raw/make_test_fixtures.R
#
# Purpose : Build every .hpr / .pin test fixture in inst/extdata/inputs/test_fixtures/, in the order
#           their dependencies need (see data-raw/README.md). All content is synthetic; no real file
#           is read. Fixed seeds: the same scripts give the same bytes (audit 41 check 14).
#
# Usage   : Rscript data-raw/make_test_fixtures.R [output folder]
# ==============================================================================

args <- commandArgs(trailingOnly = TRUE)
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1L])
root <- if (!is.na(script)) dirname(dirname(normalizePath(script, winslash = "/"))) else getwd()
out <- if (length(args)) args[1L] else file.path(root, "inst", "extdata", "inputs", "test_fixtures")
dir.create(out, showWarnings = FALSE, recursive = TRUE)
Sys.setenv(OPTBUCK_FIXTURE_DIR = normalizePath(out, winslash = "/"), OPTBUCK_ROOT = root)

GENERATORS <- c("make_hpr_test_fixture.R",        # the base .hpr (definitions and invented stems)
                "make_hpr_check_fixture.R", "make_hpr_grades_fixture.R", "make_hpr_gradeunit_fixture.R",
                "make_hpr_tuning_fixture.R", "make_reader_fixtures.R",
                "make_hpr_logsonly_fixture.R",    # from the check fixture
                "make_distribution_fixture.R", "make_pin_test_fixture.R")
for (g in GENERATORS) {
  status <- system2(file.path(R.home("bin"), "Rscript"), shQuote(file.path(root, "data-raw", g)))
  if (status != 0L) stop(g, " failed.", call. = FALSE)
}
