# ==============================================================================
# data-raw/make_pin_test_fixture.R
#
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
#
# Usage   : Rscript data-raw/make_pin_test_fixture.R
# ==============================================================================

root <- local({
  d <- normalizePath(Sys.getenv("OPTBUCK_ROOT", getwd()), winslash = "/", mustWork = FALSE)
  while (!file.exists(file.path(d, "R", "helpers_paths.R")) && dirname(d) != d) d <- dirname(d)
  d
})
dir <- Sys.getenv("OPTBUCK_FIXTURE_DIR", file.path(root, "inst", "extdata", "inputs", "test_fixtures"))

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
  con <- file(file.path(dir, f), "wb"); writeBin(charToRaw(enc2utf8(txt)), con); close(con)
  cat("Wrote", file.path("inputs", "test_fixtures", f), "\n")
}
