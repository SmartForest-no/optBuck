# ==============================================================================
# data-raw/make_test_fixtures.R
#
# Purpose : Build every .hpr / .pin test fixture in inst/extdata/inputs/test_fixtures/, one section per
#           file (or pair), in the order their dependencies need. All content is synthetic; no real file
#           is read. Fixed seeds: the same script gives the same bytes (audit 41 check 14).
#
# Usage   : Rscript data-raw/make_test_fixtures.R [output folder]
# ==============================================================================

args <- commandArgs(trailingOnly = TRUE)
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1L])
root <- if (!is.na(script)) dirname(dirname(normalizePath(script, winslash = "/"))) else getwd()
fx <- if (length(args)) args[1L] else file.path(root, "inst", "extdata", "inputs", "test_fixtures")
dir.create(fx, showWarnings = FALSE, recursive = TRUE)
fx <- normalizePath(fx, winslash = "/")
Sys.setenv(OPTBUCK_ROOT = root)

# ==============================================================================
# 1. hpr_example_synthetic.hpr (the base file; the next ones derive from it)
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
# ==============================================================================
local({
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
dest <- file.path(fx, "hpr_example_synthetic.hpr")
xml2::write_xml(xml2::read_xml(charToRaw(enc2utf8(txt)), options = "NOBLANKS"), dest)
stopifnot(!any(grepl("Latitude|Longitude|StemCoordinates|ObjectName|Address", readLines(dest, warn = FALSE))))
cat("Wrote", basename(dest), "\n")
})

# ==============================================================================
# 2. hpr_check_synthetic.hpr
# Purpose : Build inputs/test_fixtures/hpr_check_synthetic.hpr, the .hpr file audit 36 (bucking
#           check, tab 5) reads: invented stems WITH recorded logs, under the species groups and
#           products of the committed synthetic fixture hpr_example_synthetic.hpr.
#
# Privacy : nothing is read from a real file; no coordinates, names or dates are written. The script
#           refuses to write a file containing coordinate or contact fields (as audit 26 check 10).
#
# Stems (spruce group 22 unless noted; linear tapers, mm over bark = d0 - slope * position in cm;
# products 5204 Gran sagtommer, 5201 Gran massevirke, 5102 Furu massevirke):
#   1  H 560, d0 300, slope 0.35   sawlog 360 (Automatic) + waste 190 (Other manual)
#                                   = the best bucking: yield index 1
#   2  same profile                 pulpwood 380 + waste 170 (Other manual): worse than stem 1
#   3  H 900, d0 320, slope 0.20   sawlog 480 (Automatic) + pulpwood 410 (Spinning); NO StartPos recorded
#   4  H 500, d0 300, slope 0.30   sawlog 360 in a "manual only" cell (the file's price counts) +
#                                   pulpwood 130 (shorter than any length class: no price, outside limits)
#   5  H 320, d0 400, slope 0.20   pulpwood 310; the profile ends at 336 mm: possible broken top (kept)
#   6  H 900, d0 300, slope 0.25   sawlog 420 + waste 100 (Other manual, a defect zone) + pulpwood 380;
#                                   with the zone rule the best bucking equals the recorded one
#   7  multi-tree stem             left out of the check
#   8  pine (21), H 600, d0 280, slope 0.25   pulpwood 410 (Automatic) + waste 190
#   9  H 800, d0 300, slope 0.25   one waste log of 100 cm (the recorded logs cover 12.5 % of the measured
#                                   stem: left out as incomplete)
# ==============================================================================
local({
src_file <- file.path(fx, "hpr_example_synthetic.hpr")
out_file <- file.path(fx, "hpr_check_synthetic.hpr")

doc <- xml2::read_xml(src_file); xml2::xml_ns_strip(doc)
m <- xml2::xml_find_first(doc, "./Machine")
for (s in xml2::xml_find_all(m, "./Stem")) xml2::xml_remove(s)

profile <- function(H, d0, slope) {
  pos <- seq(0, H, by = 10); d <- round(d0 - slope * pos)
  list(pos = pos, d = d, f = function(p) round(d0 - slope * p),
       xml = sprintf("<StemDiameters diameterCategory=\"Over bark\"><DiameterMeasuredStartHeight>0</DiameterMeasuredStartHeight><DiameterMeasuredEndHeight>%d</DiameterMeasuredEndHeight>%s</StemDiameters>",
                     H, paste(sprintf("<DiameterValue diameterPosition=\"%d\" diameterMeasurementCategory=\"First\">%d</DiameterValue>", pos, d), collapse = "")))
}
log_xml <- function(key, pk, len, start, reason, prof, record_start = TRUE) {
  stop_pos <- start + len; ob <- function(p) prof$f(min(p, max(prof$pos))); ub <- function(p) ob(p) - 6
  dtop <- ub(stop_pos); vol_sub <- pi / 4 * (ub(start + len / 2) / 1000)^2 * len / 100
  vol_sob <- pi / 4 * (ob(start + len / 2) / 1000)^2 * len / 100
  sprintf(paste0("<Log><LogKey>%d</LogKey><ProductKey>%s</ProductKey>",
                 "<LogVolume logVolumeCategory=\"m3 (price)\" logMeasurementCategory=\"Machine\">%.4f</LogVolume>",
                 "<LogVolume logVolumeCategory=\"m3sob\" logMeasurementCategory=\"Machine\">%.4f</LogVolume>",
                 "<LogVolume logVolumeCategory=\"m3sub\" logMeasurementCategory=\"Machine\">%.4f</LogVolume>",
                 "<CuttingCategory><CuttingReason>%s</CuttingReason></CuttingCategory>%s",
                 "<LogMeasurement logMeasurementCategory=\"Machine\">",
                 "<LogDiameter logDiameterCategory=\"Butt ob\">%d</LogDiameter><LogDiameter logDiameterCategory=\"Butt ub\">%d</LogDiameter>",
                 "<LogDiameter logDiameterCategory=\"Mid ob\">%d</LogDiameter><LogDiameter logDiameterCategory=\"Mid ub\">%d</LogDiameter>",
                 "<LogDiameter logDiameterCategory=\"Top ob\">%d</LogDiameter><LogDiameter logDiameterCategory=\"Top ub\">%d</LogDiameter>",
                 "<LogLength>%d</LogLength></LogMeasurement></Log>"),
          key, pk, vol_sub, vol_sob, vol_sub, reason,
          if (record_start) sprintf("<Extension><StartPos>%d</StartPos></Extension>", start) else "",
          ob(start), ub(start), ob(start + len / 2), ub(start + len / 2), ob(stop_pos), dtop, len)
}
add_stem <- function(key, sgk, prof, logs, multi = FALSE) {
  tag <- if (multi) "MultiTreeProcessedStem" else "SingleTreeProcessedStem"
  txt <- sprintf("<Stem><StemKey>%d</StemKey><SpeciesGroupKey>%s</SpeciesGroupKey><%s><DBH>300</DBH>%s%s</%s></Stem>",
                 key, sgk, tag, prof$xml, paste(logs, collapse = ""), tag)
  xml2::xml_add_child(m, xml2::read_xml(txt))
}
chain <- function(prof, spec, record_start = TRUE) {            # spec: list(c(pk, len, reason), ...)
  start <- 0; out <- character(0)
  for (i in seq_along(spec)) {
    s <- spec[[i]]; len <- as.integer(s[2L])
    out <- c(out, log_xml(i, s[1L], len, start, s[3L], prof, record_start)); start <- start + len
  }
  out
}
p1 <- profile(560, 300, 0.35)
add_stem(1L, "22", p1, chain(p1, list(c("5204", 360, "Automatic"), c("999999", 190, "Other manual"))))
add_stem(2L, "22", p1, chain(p1, list(c("5201", 380, "Other manual"), c("999999", 170, "Other manual"))))
p3 <- profile(900, 320, 0.20)
add_stem(3L, "22", p3, chain(p3, list(c("5204", 480, "Automatic"), c("5201", 410, "Spinning")), record_start = FALSE))
p4 <- profile(500, 300, 0.30)
add_stem(4L, "22", p4, chain(p4, list(c("5204", 360, "Other manual"), c("5201", 130, "Other manual"))))
p5 <- profile(320, 400, 0.20)
add_stem(5L, "22", p5, chain(p5, list(c("5201", 310, "Automatic"))))
p6 <- profile(900, 300, 0.25)
add_stem(6L, "22", p6, chain(p6, list(c("5204", 420, "Automatic"), c("999999", 100, "Other manual"), c("5201", 380, "Automatic"))))
add_stem(7L, "22", p1, chain(p1, list(c("5204", 420, "Automatic"))), multi = TRUE)
p8 <- profile(600, 280, 0.25)
add_stem(8L, "21", p8, chain(p8, list(c("5102", 410, "Automatic"), c("999999", 190, "Other manual"))))

p9 <- profile(800, 300, 0.25)
add_stem(9L, "22", p9, chain(p9, list(c("999999", 100, "Other manual"))))

tmp <- tempfile(fileext = ".hpr"); xml2::write_xml(doc, tmp)
txt <- paste(readLines(tmp, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
if (grepl("Latitude|Longitude|StemCoordinates|ContactInformation|OperatorName|ObjectName", txt))
  stop("The fixture would contain coordinate or contact fields; not written.")
file.copy(tmp, out_file, overwrite = TRUE)
cat("Wrote", out_file, "(", file.size(out_file), "bytes )\n")
})

# ==============================================================================
# 3. hpr_grades_synthetic.hpr
# Purpose : Build inputs/test_fixtures/hpr_grades_synthetic.hpr, the .hpr file
#           audit 30 (stem grades, Phase 6) reads, from the committed
#           synthetic fixture inputs/test_fixtures/hpr_example_synthetic.hpr.
#
# Privacy : nothing is read from a real file. The species groups and products
#           of the synthetic fixture are kept (they hold no coordinates or
#           names); every stem is replaced by invented ones that copy the
#           smooth spruce profile of the old stem 1 and carry invented stem
#           grades. The script refuses to write a file containing coordinate
#           or contact fields.
#
# Stems (all spruce, group 22, unless noted):
#   101  grades 6 from 0, 3 from 300          (a rot butt: grade 6 below 3 m)
#   102  grades 3 from 0, 4 from 500, 3 from 800
#   103  no StemGrade                         (StartGrade applies)
#   104  grades 3 from 0, 6 from 295          (start snaps to 300)
#   105  pine (21), grade 2 from 0
# Product changes: "Gran massevirke" (5201) loses its
# PermittedGradesDefinition (permits all grades).
# ==============================================================================
local({
src_file <- file.path(fx, "hpr_example_synthetic.hpr")
out_file <- file.path(fx, "hpr_grades_synthetic.hpr")

doc <- xml2::read_xml(src_file); xml2::xml_ns_strip(doc)
m <- xml2::xml_find_first(doc, "./Machine")

# Products: Gran massevirke permits all grades.
for (pd in xml2::xml_find_all(m, "./ProductDefinition[ProductKey='5201']"))
  xml2::xml_remove(xml2::xml_find_first(pd, "./ClassifiedProductDefinition/PermittedGradesDefinition"))

# The profile of the old stem 1 (smooth spruce), then drop all old stems.
old <- xml2::xml_find_all(m, "./Stem")
dia <- xml2::xml_find_first(old[[1L]], "./SingleTreeProcessedStem/StemDiameters")
dia_txt <- as.character(dia)
for (s in old) xml2::xml_remove(s)

add_stem <- function(key, sgk, grades = NULL) {
  g <- if (length(grades))
    paste(sprintf("<StemGrade><GradeValue gradeStartPosition=\"%d\">%d</GradeValue></StemGrade>",
                  as.integer(grades$pos), as.integer(grades$val)), collapse = "")
  else ""
  txt <- sprintf(paste0("<Stem><StemKey>%d</StemKey><SpeciesGroupKey>%s</SpeciesGroupKey>",
                        "<SingleTreeProcessedStem><DBH>300</DBH>%s%s</SingleTreeProcessedStem></Stem>"),
                 key, sgk, g, dia_txt)
  xml2::xml_add_child(m, xml2::read_xml(txt))
}
add_stem(101L, "22", list(pos = c(0, 300), val = c(6, 3)))
add_stem(102L, "22", list(pos = c(0, 500, 800), val = c(3, 4, 3)))
add_stem(103L, "22")
add_stem(104L, "22", list(pos = c(0, 295), val = c(3, 6)))
add_stem(105L, "21", list(pos = 0, val = 2))

tmp <- tempfile(fileext = ".hpr"); xml2::write_xml(doc, tmp)
txt <- paste(readLines(tmp, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
if (grepl("Latitude|Longitude|StemCoordinates|ContactInformation|OperatorName|ObjectName", txt))
  stop("The fixture would contain coordinate or contact fields; not written.")
file.copy(tmp, out_file, overwrite = TRUE)
cat("Wrote", out_file, "(", file.size(out_file), "bytes )\n")
})

# ==============================================================================
# 4. hpr_gradeunit_{dm,cm,dm_version}.hpr
# Purpose : Build three small .hpr files for the grade position unit tests
#           (tests/testthat/test-grade-unit.R), from the committed synthetic
#           fixture inputs/test_fixtures/hpr_example_synthetic.hpr:
#             hpr_gradeunit_dm.hpr          150 invented stems, grade changes at the end of
#                                           the first log, positions written in dm, a made-up
#                                           control-system version (the positions decide)
#             hpr_gradeunit_cm.hpr          the same stems, positions in cm
#             hpr_gradeunit_dm_version.hpr  6 stems, positions in dm, the control-system
#                                           version that writes dm (TimbermaticH 1.27.17:
#                                           the version decides; too few stems for the positions)
#           "TimbermaticH 1.27.17" is the control-system version the reader knows to write dm
#           (HPR_GRADE_DM_APPS): it is the trigger the third file tests.
# Privacy : nothing is read from a real file; every stem is invented (the smooth
#           spruce profile of the old stem 1, DBH 300). No coordinates or names.
# ==============================================================================
local({
make <- function(out, n, unit_div, version) {
  doc <- xml2::read_xml(file.path(fx, "hpr_example_synthetic.hpr")); xml2::xml_ns_strip(doc)
  m <- xml2::xml_find_first(doc, "./Machine")
  pp <- seq(0, 1500, 100)      # a short smooth profile, over bark (mm)
  dia_txt <- paste0("<StemDiameters diameterCategory=\"Over bark\">", paste(sprintf("<DiameterValue diameterPosition=\"%d\" diameterMeasurementCategory=\"First\">%d</DiameterValue>", pp, round(330 * (1 - pp / 1700)^0.9)), collapse = ""), "</StemDiameters>")
  for (s in xml2::xml_find_all(m, "./Stem")) xml2::xml_remove(s)
  xml2::xml_add_child(m, xml2::read_xml(sprintf("<MachineApplicationVersion>%s</MachineApplicationVersion>", version)), .where = 0L)
  set.seed(7)
  for (i in seq_len(n)) {
    len <- sample(seq(300, 520, 10), 3L, replace = TRUE) + sample(0:9, 3L, replace = TRUE)   # not on a 10 cm grid
    logs <- paste(sprintf("<Log><LogKey>%d</LogKey><ProductKey>5201</ProductKey><LogMeasurement><LogLength>%d</LogLength></LogMeasurement></Log>",
                          1:3, len), collapse = "")
    g <- sprintf("<StemGrade><GradeValue gradeStartPosition=\"0\">5</GradeValue></StemGrade><StemGrade><GradeValue gradeStartPosition=\"%d\">2</GradeValue></StemGrade>",
                 as.integer(round(len[1L] / unit_div)))
    xml2::xml_add_child(m, xml2::read_xml(sprintf(
      "<Stem><StemKey>%d</StemKey><SpeciesGroupKey>22</SpeciesGroupKey><SingleTreeProcessedStem><DBH>300</DBH>%s%s%s</SingleTreeProcessedStem></Stem>",
      1000L + i, g, dia_txt, logs)))
  }
  tmp <- tempfile(fileext = ".hpr"); xml2::write_xml(doc, tmp)
  txt <- paste(readLines(tmp, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  if (grepl("Latitude|Longitude|StemCoordinates|ContactInformation|OperatorName|ObjectName", txt))
    stop("The fixture would contain coordinate or contact fields; not written.")
  file.copy(tmp, file.path(fx, out), overwrite = TRUE)
  cat("Wrote", out, "(", file.size(file.path(fx, out)), "bytes )\n")
}
make("hpr_gradeunit_dm.hpr", 150L, 10, "Invented 1.0")
make("hpr_gradeunit_cm.hpr", 150L, 1, "Invented 1.0")
make("hpr_gradeunit_dm_version.hpr", 6L, 10, "TimbermaticH 1.27.17")
})

# ==============================================================================
# 5. hpr_tuning_synthetic.hpr
# Purpose : Build inputs/test_fixtures/hpr_tuning_synthetic.hpr, the .hpr file
#           audit 17 uses for the Price tuning tab (roadmap 7, session 3): the
#           same species groups and products as hpr_example_synthetic.hpr
#           (Gran sagtommer has three priced lengths, 13 diameter classes and a
#           demand matrix), but 120 invented spruce stems, enough logs for the
#           tab to tune (at least 20 logs in a diameter class).
#
# Privacy : nothing is read from a real file. Every stem copies the smooth
#           spruce profile of the old stem 1 with all diameters scaled by an
#           invented factor (0.62-1.10). The script refuses to write a file
#           containing coordinate or contact fields.
# ==============================================================================
local({
src_file <- file.path(fx, "hpr_example_synthetic.hpr")
out_file <- file.path(fx, "hpr_tuning_synthetic.hpr")

doc <- xml2::read_xml(src_file); xml2::xml_ns_strip(doc)
m <- xml2::xml_find_first(doc, "./Machine")
old <- xml2::xml_find_all(m, "./Stem")
dia_txt <- as.character(xml2::xml_find_first(old[[1L]], "./SingleTreeProcessedStem/StemDiameters"))
for (s in old) xml2::xml_remove(s)

scale_profile <- function(txt, f) {
  v <- regmatches(txt, gregexpr(">[0-9]+</DiameterValue>", txt))[[1L]]
  for (x in unique(v)) {
    n <- as.integer(gsub("[^0-9]", "", x))
    txt <- gsub(x, sprintf(">%d</DiameterValue>", as.integer(round(n * f))), txt, fixed = TRUE)
  }
  txt
}
# Scaling rounds the diameters to whole mm, so some scaled profiles fail the
# .hpr cleaning (too flat or too steep). Candidates are scaled (0.80-1.20), checked
# with the app's own reader and cleaning, and the first 120 that pass are kept.
suppressMessages(pkgload::load_all(root, quiet = TRUE))   # the package (R/, inst/)
cand <- seq(0.80, 1.20, length.out = 400L)
add_stems <- function(factors, keys) for (i in seq_along(factors))
  xml2::xml_add_child(m, xml2::read_xml(sprintf(paste0("<Stem><StemKey>%d</StemKey><SpeciesGroupKey>22</SpeciesGroupKey>",
    "<SingleTreeProcessedStem><DBH>300</DBH>%s</SingleTreeProcessedStem></Stem>"),
    keys[i], scale_profile(dia_txt, factors[i]))))
add_stems(cand, 1000L + seq_along(cand))
tmp0 <- tempfile(fileext = ".hpr"); xml2::write_xml(doc, tmp0)
st <- read_hpr_stems(tmp0); smap0 <- setNames(guess_hpr_species(st$species$name, st$species$user_id), st$species$key)
ck <- hpr_stem_checks(st, smap0)
unlink(tmp0)
ok_idx <- head(ck$use, 120L)
keep <- as.integer(st$stems[[grep("key", setdiff(names(st$stems), "species_key"), value = TRUE)[1L]]][ok_idx])
for (x in xml2::xml_find_all(m, "./Stem")) xml2::xml_remove(x)
add_stems(cand[keep - 1000L], keep)
cat(length(keep), "stems kept
")
tmp <- tempfile(fileext = ".hpr"); xml2::write_xml(doc, tmp)
txt <- paste(readLines(tmp, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
if (grepl("Latitude|Longitude|StemCoordinates|ContactInformation|OperatorName|ObjectName", txt))
  stop("The fixture would contain coordinate or contact fields; not written.")
file.copy(tmp, out_file, overwrite = TRUE)
cat("Wrote", out_file, "(", file.size(out_file), "bytes )\n")
})

# ==============================================================================
# 6. hpr_cp1252_synthetic.hpr, hpr_marker_synthetic.hpr
# Builds two invented test fixtures for the reader repair (0.3.1) from the
# synthetic example: (1) a file that declares UTF-8 but has a windows-1252 byte
# in the header, (2) a file that starts with the literal text "<U+FEFF>".
# Nothing from a real file is used.
# ==============================================================================
local({
src <- readBin(file.path(fx, "hpr_example_synthetic.hpr"), "raw", file.size(file.path(fx, "hpr_example_synthetic.hpr")))
txt <- rawToChar(src)
# (1) an "ø" in windows-1252 (byte 0xF8) in a comment line of the header
decl_end <- regexpr("?>", txt, fixed = TRUE) + 1L
line <- charToRaw("\n<!-- Eksempel fra \xf8st (synthetic) -->")
Encoding(txt) <- "bytes"
b <- charToRaw(txt)
out1 <- c(b[seq_len(decl_end)], line, b[(decl_end + 1L):length(b)])
writeBin(out1, file.path(fx, "hpr_cp1252_synthetic.hpr"))
# (2) literal marker text before the XML declaration
writeBin(c(charToRaw("<U+FEFF>"), b), file.path(fx, "hpr_marker_synthetic.hpr"))
})

# ==============================================================================
# 7. hpr_logsonly_synthetic.hpr (from the check file)
# Builds inst/extdata/inputs/test_fixtures/hpr_logsonly_synthetic.hpr: the invented check fixture
# (hpr_check_synthetic.hpr) with every StemDiameters block removed, so the file has recorded logs
# (Butt/Mid/Top diameters), DBH and DBHHeight but no stem profiles (as the older John Deere files).
# Nothing comes from a real file.
# ==============================================================================
local({
x <- paste(readLines(file.path(fx, "hpr_check_synthetic.hpr"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
n0 <- lengths(regmatches(x, gregexpr("<StemDiameters", x, fixed = TRUE)))
x <- gsub("(?s)<StemDiameters(?:\\s[^>]*)?>.*?</StemDiameters>", "", x, perl = TRUE)
stopifnot(!grepl("StemDiameters", x, fixed = TRUE), !grepl("StemCoordinates", x, fixed = TRUE))
writeBin(charToRaw(paste0(x, "\n")), file.path(fx, "hpr_logsonly_synthetic.hpr"))
cat("removed", n0, "StemDiameters blocks\n")
})

# ==============================================================================
# 8. distribution_synthetic.{hpr,pin}
# Purpose : Build the small synthetic product files audit 34 reads (Phase 7a):
#             inputs/test_fixtures/distribution_synthetic.hpr  (.hpr, no stems)
#             inputs/test_fixtures/distribution_synthetic.pin  (.pin)
#           Both hold the same two products per species group:
#             "Spruce Timber"  with a LengthDistributionDefinition and a target
#                              Distribution per cell (30 / 45 / 25 on three
#                              lengths, 0 on the shortest; one diameter class
#                              has 20 / 50 / 30)
#             "Spruce Fibre" without any distribution data
#
# Privacy : everything is invented here from literals; no real file is read.
# ==============================================================================
local({
classes <- function(x) paste0("<DiameterClass><DiameterClassLowerLimit>", x, "</DiameterClassLowerLimit></DiameterClass>", collapse = "")
lclasses <- function(x) paste0("<LengthClass><LengthClassLowerLimit>", x, "</LengthClassLowerLimit><LengthClassMargin>0</LengthClassMargin></LengthClass>", collapse = "")
cell <- function(d, l, price, dist)
  sprintf(paste0('<ProductMatrixItem diameterClassLowerLimit="%d" lengthClassLowerLimit="%d"><Price>%s</Price>',
                 '%s<Limitation>0</Limitation><BuckingCriteria>No limit</BuckingCriteria></ProductMatrixItem>'),
          d, l, price, if (is.na(dist)) "" else sprintf("<Distribution>%s</Distribution>", dist))

saw_d <- c(180, 250, 320); saw_l <- c(370, 430, 490, 550)
dist_for <- function(d, l) {
  v <- if (d == 250) c(0, 20, 50, 30) else c(0, 30, 45, 25)
  v[match(l, saw_l)]
}
saw_cells <- paste(unlist(lapply(saw_d, function(d) lapply(saw_l, function(l)
  cell(d, l, 400 + d / 10 + l / 10, dist_for(d, l))))), collapse = "")
pulp_d <- c(60, 100); pulp_l <- c(300, 310)
pulp_cells <- paste(unlist(lapply(pulp_d, function(d) lapply(pulp_l, function(l)
  cell(d, l, 250 + l / 100, NA)))), collapse = "")

body <- function(name, grp, d, l, dmax, cells, ld, extra_end) paste0(
  "<ProductName>", name, "</ProductName><ProductGroupName>", grp, "</ProductGroupName>",
  "<DiameterDefinition><DiameterClasses>", classes(d), "<DiameterClassMAX>", dmax, "</DiameterClassMAX></DiameterClasses>",
  "<DiameterMINTop>", min(d), "</DiameterMINTop></DiameterDefinition>",
  "<LengthDefinition>", lclasses(l), "<LengthClassMAX>", max(l) + 9, "</LengthClassMAX></LengthDefinition>",
  '<PriceDefinition><VolumeDiameterAdjustment>Rounded downwards to nearest cm</VolumeDiameterAdjustment>',
  '<VolumeDiameterCategory volumeDiameterTopPosition="0">Top</VolumeDiameterCategory>',
  '<VolumeLengthCategory>Length as defined in LengthClasses</VolumeLengthCategory></PriceDefinition>',
  ld, "<ProductMatrixes>", cells, "</ProductMatrixes>", extra_end)
ld_xml <- paste0('<LengthDistributionDefinition modificationRestricted="false"><DistributionAllowed>true</DistributionAllowed>',
                 "<DistributionCategory>Volume of logs</DistributionCategory><MAXDeviation>4</MAXDeviation>",
                 "<DistributionWithinProduct>true</DistributionWithinProduct></LengthDistributionDefinition>")

# ---- .hpr ----------------------------------------------------------------------------
hpr <- paste0(
  '<?xml version="1.0" encoding="utf-8"?>\n',
  '<HarvestedProduction messageType="hpr" diameterUnit="mm" lengthUnit="cm" version="3.3" ',
  'xmlns="urn:skogforsk:stanford2010"><Machine>',
  "<SpeciesGroupDefinition><SpeciesGroupKey>1</SpeciesGroupKey><SpeciesGroupName>Spruce</SpeciesGroupName></SpeciesGroupDefinition>",
  "<ProductDefinition><ProductKey>101</ProductKey><ClassifiedProductDefinition>",
  body("Spruce Timber", "Sawlog", saw_d, saw_l, 600, saw_cells, ld_xml, "<SpeciesGroupKey>1</SpeciesGroupKey>"),
  "</ClassifiedProductDefinition></ProductDefinition>",
  "<ProductDefinition><ProductKey>102</ProductKey><ClassifiedProductDefinition>",
  body("Spruce Fibre", "Pulpwood", pulp_d, pulp_l, 300, pulp_cells, "", "<SpeciesGroupKey>1</SpeciesGroupKey>"),
  "</ClassifiedProductDefinition></ProductDefinition>",
  "</Machine></HarvestedProduction>\n")

# ---- .pin ----------------------------------------------------------------------------
pin <- paste0(
  '<?xml version="1.0" encoding="utf-8"?>\n',
  '<ProductInstruction messageType="pin" diameterUnit="mm" lengthUnit="cm" version="3.3" ',
  'xmlns="urn:skogforsk:stanford2010">',
  "<ProductDefinition><ProductUserID>EXT1</ProductUserID><ClassifiedProductDefinition>",
  body("Spruce Timber", "Sawlog", saw_d, saw_l, 600, saw_cells, ld_xml, "<SpeciesGroupUserID>EX_Spruce</SpeciesGroupUserID>"),
  "</ClassifiedProductDefinition></ProductDefinition>",
  "<ProductDefinition><ProductUserID>EXF1</ProductUserID><ClassifiedProductDefinition>",
  body("Spruce Fibre", "Pulpwood", pulp_d, pulp_l, 300, pulp_cells, "", "<SpeciesGroupUserID>EX_Spruce</SpeciesGroupUserID>"),
  "</ClassifiedProductDefinition></ProductDefinition>",
  "</ProductInstruction>\n")

for (x in list(list(hpr, "distribution_synthetic.hpr"), list(pin, "distribution_synthetic.pin"))) {
  if (grepl("StemCoordinates|Latitude|Longitude|ObjectName", x[[1]])) stop("coordinate or contact field in fixture")
  writeBin(charToRaw(enc2utf8(x[[1]])), file.path(fx, x[[2]]))
  cat("wrote", x[[2]], "\n")
}
})

# ==============================================================================
# 9. pin_{minimal,full}_synthetic.pin
# Purpose : Build the synthetic .pin files audit 32 reads (Phase 5b):
#             inputs/test_fixtures/pin_minimal_synthetic.pin  hand-made layout:
#               a header with two dates, four products, no PriceDefinition, no
#               DiameterMINTop, no top position, no grades
#             inputs/test_fixtures/pin_full_synthetic.pin     machine layout:
#               header with sender, Extension blocks, permitted grades,
#               PriceDefinition, DiameterMINTop/MAXButt, top position, cutting
#               window, distribution and limitation, LogColorMarking, and cells
#               of every BuckingCriteria kind
#
# Privacy : everything is invented here from literals and formulas. No real .pin or .hpr
#           file is read or copied. The script refuses to write a file that holds a
#           coordinate or contact element (the audit injects invented
#           coordinates into a temp copy to test that they are never read).
# ==============================================================================
local({
ROOT_OPEN <- paste0('<ProductInstruction xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" ',
                    'xmlns:xsd="http://www.w3.org/2001/XMLSchema" messageType="pin" ',
                    'diameterUnit="mm" lengthUnit="cm" version="3.3" versionDate="2017-02-06" ',
                    'xmlns="urn:skogforsk:stanford2010">')

cell <- function(d, l, price, crit, full = FALSE)
  sprintf(paste0('<ProductMatrixItem diameterClassLowerLimit="%d" lengthClassLowerLimit="%d"><Price>%s</Price>',
                 '<Distribution>0</Distribution><Limitation>0</Limitation><BuckingCriteria>%s</BuckingCriteria>%s',
                 '</ProductMatrixItem>'),
          d, l, price, crit,
          if (full) '<LogColorMarking><Color1>false</Color1><Color2>false</Color2><Color3>false</Color3></LogColorMarking>' else "")
classes <- function(x) paste0("<DiameterClass><DiameterClassLowerLimit>", x, "</DiameterClassLowerLimit></DiameterClass>", collapse = "")
lengths_ <- function(x) paste0("<LengthClass><LengthClassLowerLimit>", x, "</LengthClassLowerLimit></LengthClass>", collapse = "")

# ---- minimal layout --------------------------------------------------------------------
mini_product <- function(uid, name, species, d_classes, d_max, l_classes, l_max, prices) {
  cells <- unlist(lapply(seq_along(d_classes), function(i) lapply(seq_along(l_classes), function(j)
    cell(d_classes[i], l_classes[j], prices[i, j], "Price"))))
  paste0('<ProductDefinition><ProductUserID agency="Other">', uid, "</ProductUserID><ClassifiedProductDefinition>",
         "<ProductName>", name, "</ProductName><ProductInfo>Synthetic</ProductInfo>",
         '<SpeciesGroupUserID agency="Other">', species, "</SpeciesGroupUserID>",
         "<DiameterDefinition><DiameterClasses>", classes(d_classes), "<DiameterClassMAX>", d_max,
         "</DiameterClassMAX></DiameterClasses></DiameterDefinition>",
         "<LengthDefinition>", lengths_(l_classes), "<LengthClassMAX>", l_max, "</LengthClassMAX></LengthDefinition>",
         "<ProductMatrixes>", paste(cells, collapse = ""), "</ProductMatrixes></ClassifiedProductDefinition></ProductDefinition>")
}
# prices (SEK-like units, formula): base + 7 x diameter rank + 3 x length rank
grid <- function(base, nd, nl) outer(seq_len(nd) - 1L, seq_len(nl) - 1L, function(i, j) base + 7 * i + 3 * j)
minimal <- paste0(
  '<?xml version="1.0" encoding="utf-8"?>\n', ROOT_OPEN,
  "<ProductInstructionHeader><CreationDate>2000-02-03T04:05:06+01:00</CreationDate>",
  "<ModificationDate>2000-02-03T04:05:06+01:00</ModificationDate></ProductInstructionHeader>\n",
  mini_product("EXPS", "Pine Saw", "EX_Pine", c(170, 240, 330), 520, c(320, 440), 560, grid(81, 3, 2)), "\n",
  mini_product("EXPP", "Pine Pulp", "EX_Pine", c(50, 110), 265, c(280, 320), 330, grid(43, 2, 2)), "\n",
  mini_product("EXSS", "Spruce Saw", "EX_Spruce", c(170, 240, 330), 520, c(320, 440), 560, grid(77, 3, 2)), "\n",
  mini_product("EXSP", "Spruce Pulp", "EX_Spruce", c(50, 110), 265, c(280, 320), 330, grid(39, 2, 2)), "\n",
  "</ProductInstruction>\n")

# ---- full layout -----------------------------------------------------------------------
ext <- "<Extension><ExampleSetting>1</ExampleSetting></Extension>"
extras <- paste0("<ManualFreeBuck>true</ManualFreeBuck><TopLogFreeBuck>true</TopLogFreeBuck>",
                 "<ProductCondition>Buck always</ProductCondition>",
                 '<CuttingWindowDefinition modificationRestricted="false"><LowerLengthLimit>3</LowerLengthLimit>',
                 "<UpperLengthLimit>12</UpperLengthLimit></CuttingWindowDefinition>")
tail_defs <- paste0('<LengthDistributionDefinition modificationRestricted="false"><DistributionAllowed>true</DistributionAllowed>',
                    "<DistributionCategory>Volume of logs</DistributionCategory><MAXDeviation>7</MAXDeviation>",
                    "<DistributionWithinProduct>true</DistributionWithinProduct></LengthDistributionDefinition>",
                    '<LimitationDefinition modificationRestricted="false"><LimitationCategory>No limitation</LimitationCategory>',
                    "<LimitationResult>No action</LimitationResult></LimitationDefinition>")
grades <- function(g) paste0('<PermittedGradesDefinition modificationRestricted="false">',
                             paste0("<PermittedGradeNumber>", g, "</PermittedGradeNumber>", collapse = ""),
                             "<GradeToleranceTop>15</GradeToleranceTop><GradeToleranceButt>15</GradeToleranceButt>",
                             "</PermittedGradesDefinition>")
NOLIM <- "No limit"
MAN   <- "Only logs bucked manually allowed"
EXCL  <- "The log is excluded from apportionment bucking,only bucking according to value allowed"
FORB  <- "Forbidden to buck the log even manually"

pulp_cells <- c(
  cell(40, 280, 112, MAN, TRUE),  cell(40, 320, 117, NOLIM, TRUE), cell(40, 350, 122, NOLIM, TRUE),
  cell(60, 280, 131, NOLIM, TRUE), cell(60, 320, 136, NOLIM, TRUE), cell(60, 350, 141, EXCL, TRUE),
  cell(80, 280, 150, NOLIM, TRUE), cell(80, 320, 155, NOLIM, TRUE), cell(80, 350, 160, NOLIM, TRUE))
pulp <- paste0(
  '<ProductDefinition><ProductUserID agency="Other">PULP_Pine</ProductUserID><ClassifiedProductDefinition>',
  "<ProductName>Pine Pulpwood Full</ProductName><ModificationDate>2001-02-03T04:05:06.007+01:00</ModificationDate>",
  '<ProductInfo modificationRestricted="false">Example</ProductInfo><ProductVersion modificationRestricted="false">2</ProductVersion>',
  "<ProductBuyer><Address /><BusinessName>Example buyer</BusinessName></ProductBuyer>",
  "<ProductGroupName>Pulpwood</ProductGroupName>", ext, "<ProductPresentationOrder>4</ProductPresentationOrder>",
  '<DiameterDefinition modificationRestricted="false"><DiameterClasses diameterClassCategory="Top">',
  classes(c(40, 60, 80)), "<DiameterClassMAX>420</DiameterClassMAX>",
  "<DiameterClassAdjustment>DiameterClassAdjustment1</DiameterClassAdjustment>",
  "<DiameterUnderBark>true</DiameterUnderBark></DiameterClasses><DiameterTopPosition>10</DiameterTopPosition></DiameterDefinition>",
  '<LengthDefinition modificationRestricted="false"><LengthClassAdjustment>LengthClassAdjustment1</LengthClassAdjustment>',
  paste0("<LengthClass><LengthClassLowerLimit>", c(280, 320, 350),
         "</LengthClassLowerLimit><LengthClassMargin>0</LengthClassMargin></LengthClass>", collapse = ""),
  "<LengthClassMAX>390</LengthClassMAX></LengthDefinition>",
  '<PriceDefinition modificationRestricted="false"><VolumeDiameterAdjustment>Measured diameter in mm</VolumeDiameterAdjustment>',
  '<VolumeDiameterCategory volumeDiameterTopPosition="10">All diameters (solid volume)</VolumeDiameterCategory>',
  "<VolumeLengthCategory>Physical length cm</VolumeLengthCategory><VolumeUnderBark>true</VolumeUnderBark></PriceDefinition>",
  extras, grades(1:7), tail_defs,
  '<ProductMatrixes modificationRestrictedPrice="false">', paste(pulp_cells, collapse = ""), "</ProductMatrixes>",
  '<SpeciesGroupUserID agency="Buyer">EX_Tall_A</SpeciesGroupUserID></ClassifiedProductDefinition></ProductDefinition>')

saw_cells <- c(
  cell(170, 320, 812, NOLIM, TRUE), cell(170, 440, 853, NOLIM, TRUE),
  cell(240, 320, 903, NOLIM, TRUE), cell(240, 440, 944, NOLIM, TRUE),
  cell(330, 320, 994, FORB, TRUE),  cell(330, 440, 1035, NOLIM, TRUE))
saw <- paste0(
  '<ProductDefinition><ProductUserID agency="Other">SAW_Spruce</ProductUserID><ClassifiedProductDefinition>',
  "<ProductName>Spruce Sawlog Full</ProductName><ProductGroupName>Tømmer</ProductGroupName>", ext,
  '<DiameterDefinition modificationRestricted="false"><DiameterClasses diameterClassCategory="Top">',
  classes(c(170, 240, 330)), "<DiameterClassMAX>580</DiameterClassMAX>",
  "<DiameterClassAdjustment>DiameterClassAdjustment1</DiameterClassAdjustment>",
  "<DiameterUnderBark>true</DiameterUnderBark></DiameterClasses>",
  "<DiameterMINTop>170</DiameterMINTop><DiameterMAXButt>660</DiameterMAXButt><DiameterTopPosition>0</DiameterTopPosition></DiameterDefinition>",
  '<LengthDefinition modificationRestricted="false"><LengthClassAdjustment>LengthClassAdjustment1</LengthClassAdjustment>',
  paste0("<LengthClass><LengthClassLowerLimit>", c(320, 440),
         "</LengthClassLowerLimit><LengthClassMargin>0</LengthClassMargin></LengthClass>", collapse = ""),
  "<LengthClassMAX>560</LengthClassMAX></LengthDefinition>",
  '<PriceDefinition modificationRestricted="false"><VolumeDiameterAdjustment>', "Measured diameter rounded downwards to cm",
  '</VolumeDiameterAdjustment><VolumeDiameterCategory volumeDiameterTopPosition="0">Top</VolumeDiameterCategory>',
  "<VolumeLengthCategory>Length as defined in LengthClasses</VolumeLengthCategory><VolumeUnderBark>true</VolumeUnderBark></PriceDefinition>",
  extras, grades(1:2), tail_defs,
  '<ProductMatrixes modificationRestrictedPrice="false">', paste(saw_cells, collapse = ""), "</ProductMatrixes>",
  '<SpeciesGroupUserID agency="Buyer">EX_Gran_B</SpeciesGroupUserID></ClassifiedProductDefinition></ProductDefinition>')

full <- paste0(
  '<?xml version="1.0"?>\n', sub("diameterUnit", 'areaUnit="ha" diameterUnit', ROOT_OPEN, fixed = TRUE),
  "<ProductInstructionHeader><SenderApplication>Example sender</SenderApplication>",
  "<CreationDate>2000-03-04T05:06:07.008+01:00</CreationDate>",
  "<ModificationDate>2000-03-04T05:06:07.008+01:00</ModificationDate>",
  "<CountryCode>999</CountryCode></ProductInstructionHeader>\n", pulp, "\n", saw, "\n</ProductInstruction>\n")

# ---- write, refusing private elements --------------------------------------------------
forbidden <- "Latitude|Longitude|Altitude|Coordinate|ContactInformation|FirstName|LastName|ObjectName|OperatorDefinition"
for (f in c("pin_minimal_synthetic.pin", "pin_full_synthetic.pin")) {
  txt <- if (f == "pin_minimal_synthetic.pin") minimal else full
  if (grepl(forbidden, txt)) stop("Refusing to write ", f, ": it holds a coordinate or contact element.")
  if (is.null(xml2::read_xml(txt))) stop(f, " is not well-formed.")
  con <- file(file.path(fx, f), "wb"); writeBin(charToRaw(enc2utf8(txt)), con); close(con)
  cat("Wrote", file.path("inputs", "test_fixtures", f), "\n")
}
})
