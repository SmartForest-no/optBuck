# ==============================================================================
# data-raw/make_hpr_test_fixture.R
#
# Purpose : Build inputs/test_fixtures/hpr_example_synthetic.hpr, the base .hpr fixture of the tests
#           and audits (25, 26, 28, 31) and the source of the derived .hpr fixtures.
#
# Source  : everything is invented here from literals and the formulas below. No file is read.
#           (Until 2026-12 this fixture copied species groups and products from a real example file.)
#
# Species groups : 21 Furu, 22 Gran (pine / spruce), 23 Lauv, 24 Flis (not used by optBuck); grades
#           1-6 ("Klasse n"), StartGrade 3; DBHHeight 125 (Furu), 115 (the others). No bark function.
# Products: price = base + d_step x diameter class rank + l_step x length class rank (ranks from 0).
#           Each product carries one or more things the tests need:
#             5101 Furu sagtommer   non-whole-dm lengths (price length = class lower limit), a
#                                   non-whole-cm class (213 mm), a fully forbidden first class and
#                                   forbidden length columns that differ below and from 213 mm
#             5102 Furu massevirke  manual-only cells
#             5201 Gran massevirke  manual-only cells; an inner class (135 mm) a test can forbid
#             5202 Gran energi      one length, grade 6 only (not the reference grade)
#             5203 Gran kubb        a small sawlog with one length (325 cm)
#             5204 Gran sagtommer   Norwegian mid, non-whole-cm min top (146 mm), 13 diameter
#                                   classes, a demand matrix, a manual-only length (360 cm)
#             5301 Lauvvirke, 5401 Biomassevirke   species groups that are not used
# Stems   : invented, positions in cm from the felling cut, diameters in mm. Stem 1 is a smooth spruce;
#           2-5 are bucked (pine, non-monotonic, off-grid, without DBH); 6-13 are dropped, one per
#           reason (audit 26).
#
# Usage   : Rscript data-raw/make_hpr_test_fixture.R   (or all fixtures: data-raw/make_test_fixtures.R)
# ==============================================================================

root <- local({
  d <- normalizePath(Sys.getenv("OPTBUCK_ROOT", getwd()), winslash = "/", mustWork = FALSE)
  while (!file.exists(file.path(d, "R", "helpers_paths.R")) && dirname(d) != d) d <- dirname(d)
  d
})
fx <- Sys.getenv("OPTBUCK_FIXTURE_DIR", file.path(root, "inst", "extdata", "inputs", "test_fixtures"))

el <- function(tag, ..., attr = "") paste0("<", tag, attr, ">", paste0(..., collapse = ""), "</", tag, ">")

species <- function(key, name, uid, dbh_height) el("SpeciesGroupDefinition",
  el("SpeciesGroupUserID", uid, attr = " agency=\"Other\""), el("SpeciesGroupName", name),
  el("Grades", el("StartGrade", 3),
     paste0(vapply(1:6, function(g) el("Grade", el("GradeNumber", g), el("GradeName", paste("Klasse", g))), ""), collapse = ""),
     attr = " modificationRestricted=\"false\""),
  el("DBHHeight", dbh_height, attr = " modificationRestricted=\"false\""),
  el("SpeciesGroupKey", key))

FORBIDDEN <- "Forbidden to buck the log even manually"
MANUAL <- "Only logs bucked manually allowed"
MM <- "Measured diameter in mm"; CM <- "Measured diameter rounded downwards to cm"
SOLID <- "All diameters (solid volume)"
PHYS <- "Physical length cm"

# forbidden / manual: functions (diameter class, length class) -> TRUE.
# dist: NULL, or a function (diameter rank, length rank) -> percent.
product <- function(key, name, group, sp, dia, dia_max, min_top, max_butt, top_pos, lengths, len_max,
                    method, adjustment, volume_length, grades, base, d_step, l_step,
                    forbidden = function(d, l) FALSE, manual = function(d, l) FALSE, dist = NULL) {
  items <- character(0)
  for (i in seq_along(dia)) for (j in seq_along(lengths)) {
    crit <- if (forbidden(dia[i], lengths[j])) FORBIDDEN else if (manual(dia[i], lengths[j])) MANUAL else "No limit"
    items <- c(items, el("ProductMatrixItem",
      el("Price", base + d_step * (i - 1L) + l_step * (j - 1L)),
      if (!is.null(dist)) el("Distribution", dist(i, j)),
      el("Limitation", 0), el("BuckingCriteria", crit),
      attr = sprintf(" diameterClassLowerLimit=\"%d\" lengthClassLowerLimit=\"%d\"", as.integer(dia[i]), as.integer(lengths[j]))))
  }
  el("ProductDefinition", el("ProductKey", key), el("ClassifiedProductDefinition",
    el("ProductName", name), el("ProductGroupName", group),
    el("DiameterDefinition",
       el("DiameterClasses",
          paste0("<DiameterClass><DiameterClassLowerLimit>", dia, "</DiameterClassLowerLimit></DiameterClass>", collapse = ""),
          el("DiameterClassMAX", dia_max), el("DiameterClassAdjustment", "DiameterClassAdjustment1"),
          el("DiameterUnderBark", "true"), attr = " diameterClassCategory=\"Top\""),
       el("DiameterMINTop", min_top), el("DiameterMAXButt", max_butt), el("DiameterTopPosition", top_pos),
       attr = " modificationRestricted=\"false\""),
    el("LengthDefinition", el("LengthClassAdjustment", "LengthClassAdjustment1"),
       paste0("<LengthClass><LengthClassLowerLimit>", lengths, "</LengthClassLowerLimit><LengthClassMargin>0</LengthClassMargin></LengthClass>", collapse = ""),
       el("LengthClassMAX", len_max), attr = " modificationRestricted=\"false\""),
    el("PriceDefinition", el("VolumeDiameterAdjustment", adjustment),
       el("VolumeDiameterCategory", method, attr = sprintf(" volumeDiameterTopPosition=\"%d\"", as.integer(top_pos))),
       el("VolumeLengthCategory", volume_length), el("VolumeUnderBark", "true"), attr = " modificationRestricted=\"false\""),
    el("PermittedGradesDefinition", paste0("<PermittedGradeNumber>", grades, "</PermittedGradeNumber>", collapse = ""),
       attr = " modificationRestricted=\"false\""),
    el("ProductMatrixes", paste0(items, collapse = "")),
    el("SpeciesGroupKey", sp)))
}

PULP_DIA <- c(45, 90, 135, 180)
PULP_LEN <- c(310, 350, 380, 410, 440, 470, 500)
SAW_D <- c(146, 155, 170, 190, 210, 230, 250, 270, 290, 310, 330, 350, 370)
BROAD_D <- c(55, 105, 155, 205, 255, 305)

products <- c(
  product(5101, "Furu sagtømmer", "Tømmer", 21, c(135, 150, 165, 185, 195, 213, 235, 255, 285, 325), 480, 150, 620, 10,
          c(346, 358, 374, 386, 400, 434, 464, 494, 524), 539, "Top", MM, "Length as defined in LengthClasses", 2:3,
          base = 310, d_step = 47, l_step = 11,
          forbidden = function(d, l) d == 135 || (d < 213 && l %in% c(386, 434)) || (d >= 213 && l %in% c(358, 400))),
  product(5102, "Furu massevirke", "Massevirke", 21, PULP_DIA, 680, 45, 690, 0, PULP_LEN, 530, SOLID, MM, PHYS, 2:5,
          base = 205, d_step = 9, l_step = 2, manual = function(d, l) d < 135 && l %in% c(310, 350)),
  product(5201, "Gran massevirke", "Massevirke", 22, PULP_DIA, 680, 45, 690, 0, PULP_LEN, 510, SOLID, MM, PHYS, 2:5,
          base = 232, d_step = 11, l_step = 3, manual = function(d, l) d < 135 && l == 350),
  product(5202, "Gran energi", "Massevirke", 22, c(45, 95, 145, 195, 245, 295, 345, 395), 680, 45, 690, 0, 280, 290,
          SOLID, MM, PHYS, 6, base = 117, d_step = 0, l_step = 0),
  product(5203, "Gran kubb", "Tømmer", 22, c(110, 125, 145, 165, 185, 205), 228, 110, 320, 0, 325, 335,
          SOLID, MM, PHYS, 2:3, base = 333, d_step = 13, l_step = 0),
  product(5204, "Gran sagtømmer", "Tømmer", 22, SAW_D, 590, 146, 640, 10, c(360, 420, 480, 540), 555,
          "Calculated Norwegian mid", CM, "Rounded downwards to nearest dm-module", 2:3,
          base = 402, d_step = 29, l_step = 17, manual = function(d, l) l == 360,
          dist = function(i, j) c(0, 52 - 3 * (i - 1L), 31, 17 + 3 * (i - 1L))[j]),
  product(5301, "Lauvvirke", "Massevirke", 23, BROAD_D, 880, 55, 890, 0,
          c(310, 350, 380, 410, 440, 470, 500, 530), 545, SOLID, MM, PHYS, 1:6, base = 141, d_step = 6, l_step = 1,
          manual = function(d, l) d == 55 && l %in% c(310, 350)),
  product(5401, "Biomassevirke", "Massevirke", 24, BROAD_D, 680, 55, 720, 0,
          c(350, 380, 410, 440, 470, 500, 530), 565, SOLID, MM, PHYS, 1:6, base = 126, d_step = 4, l_step = 1,
          manual = function(d, l) d == 55 && l == 350),
  el("ProductDefinition", el("ProductKey", 999999), el("UnclassifiedProductDefinition", el("ProductName", "Unclassified"))))

# Invented stems.
stem <- function(key, sgk, pos = NULL, d = NULL, dbh = 300, kind = "SingleTreeProcessedStem", category = "Over bark") {
  body <- paste0(
    if (!is.null(dbh)) el("DBH", dbh) else "",
    if (!is.null(pos)) el("StemDiameters",
      paste0(sprintf("<DiameterValue diameterPosition=\"%s\" diameterMeasurementCategory=\"First\">%d</DiameterValue>",
                     as.character(pos), as.integer(round(d))), collapse = ""),
      attr = sprintf(" diameterCategory=\"%s\"", category)) else "")
  el("Stem", el("StemKey", key), el("SpeciesGroupKey", sgk), el(kind, body))
}
smooth <- function(top, d0, k) { p <- seq(0, top, by = 10); list(p = p, d = d0 - k * p) }
s1 <- smooth(1800, 330, 0.15)
s2 <- smooth(1500, 300, 0.14)
s3 <- smooth(1200, 280, 0.15); s3$d[s3$p >= 400 & s3$p <= 450] <- s3$d[s3$p >= 400 & s3$p <= 450] + 15
p4 <- c(seq(0, 1000, by = 25), 1012)
s5 <- smooth(600, 220, 0.2)
s11 <- smooth(100, 250, 0.2)
stems <- c(
  stem(1, 22, s1$p, s1$d),                                   # spruce, smooth
  stem(2, 21, s2$p, s2$d, dbh = 999),                        # pine; the file DBH (999) is not used
  stem(3, 22, s3$p, s3$d),                                   # spruce, a local diameter increase
  stem(4, 22, p4, 260 - 0.16 * p4),                          # spruce, off the 10 cm grid
  stem(5, 22, s5$p, s5$d, dbh = NULL),                       # spruce without DBH
  stem(6, 23, s1$p, s1$d),                                   # Lauv: Not used
  stem(7, 22, kind = "MultiTreeProcessedStem"),              # multi-tree, no profile
  stem(8, 22),                                               # no StemDiameters
  stem(9, 22, s1$p, s1$d, category = "Under bark"),          # under bark
  stem(2, 22, s1$p, s1$d),                                   # StemKey 2 again
  stem(11, 22, s11$p, s11$d),                                # ends below 1.3 m above ground
  stem(12, 22, s1$p[-(1:2)], s1$d[-(1:2)]),                  # starts at 20 cm, not at the cut
  stem(13, 22, s1$p, s1$d * 6))                              # 1,980 mm at the butt: a unit error

txt <- paste0('<HarvestedProduction messageType="hpr" diameterUnit="mm" lengthUnit="cm" volumeUnit="m3" version="3.3" ',
  'xmlns="urn:skogforsk:stanford2010"><Machine machineCategory="Harvester">',
  species(21, "Furu", "EX1_Furu", 125), species(22, "Gran", "EX2_Gran", 115),
  species(23, "Lauv", "EX3_Lauv", 115), species(24, "Flis", "EX4_Flis", 115),
  paste0(products, collapse = ""), paste0(stems, collapse = ""), "</Machine></HarvestedProduction>")
dir.create(fx, showWarnings = FALSE, recursive = TRUE)
dest <- file.path(fx, "hpr_example_synthetic.hpr")
xml2::write_xml(xml2::read_xml(charToRaw(enc2utf8(txt)), options = "NOBLANKS"), dest)
stopifnot(!any(grepl("Latitude|Longitude|StemCoordinates|ObjectName|Address", readLines(dest, warn = FALSE))))
cat("Wrote", basename(dest), "\n")
