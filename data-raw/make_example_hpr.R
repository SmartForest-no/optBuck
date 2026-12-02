# ==============================================================================
# data-raw/make_example_hpr.R
#
# Purpose : Build inst/extdata/example.hpr, the example file of the package: a fully synthetic
#           StanForD 2010 harvester production file. Nothing in it comes from a real file: every stem,
#           grade section, product, price, demand matrix, log and header value is made by this script
#           from the distributions and formulas below. No real names, places or coordinates.
#
# Usage   : Rscript data-raw/make_example_hpr.R [output file]       (default inst/extdata/example.hpr)
#           The seed is fixed: the same script, R and taperNOR give the same bytes (audit 41).
#           Needs only base R and taperNOR; it does not use optBuck's own code, so a change in
#           optBuck does not change the file.
#
# Contents
#   Species groups : 1 Gran (spruce), 2 Furu (pine), 3 Lauv (broadleaf, not bucked by optBuck).
#   Bark           : Swedish Zacco, double bark (mm) = A + B x diameter over bark (mm). Published example
#                    coefficients (spruce 3.18 + 0.042 d; pine, transition ("mellan") bark, 4.17 + 0.0344 d)
#                    from http://slojd-data.se/virke/fakta/bark.htm, which cites Virkesmatningsradet,
#                    VMR 1-99 bilaga 1. The broadleaf group deducts nothing ("None").
#   Stems          : DBH log-normal per species; height from a Naslund curve plus noise; stem profile from
#                    taperNOR (over bark) with a small stem-level and point noise, never increasing; stump
#                    height normal around 15 cm; measured up to about 60 mm; a few broken tops.
#   Stem grades    : 1 normal, 2 lower quality (some butts and tops), 3 energy only (some rotten butts).
#   Prices         : price(NOK/m3) = base + diameter step x min(class rank, cap) + length step x length rank
#                    (ranks from 0), see PRODUCTS below.
#   Demand         : (sawlogs) per diameter class a bell over the length classes whose peak moves to longer
#                    logs with the diameter, whole percent adding to 100; volume based, distribution on.
#   Recorded logs  : a simulated operator. Dynamic programming on a 10 cm grid with the price list
#                    disturbed cell by cell (log-normal), some logs chosen at random (manual cuts), some
#                    butts cut off by hand (defects), and a few centimetres of over-length.
# ==============================================================================

SEED <- 20300101L

args <- commandArgs(trailingOnly = TRUE)
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1L])
root <- if (!is.na(script)) dirname(dirname(normalizePath(script, winslash = "/"))) else getwd()
OUT <- if (length(args)) args[1L] else file.path(root, "inst", "extdata", "example.hpr")
if (!requireNamespace("taperNOR", quietly = TRUE)) stop("Package 'taperNOR' is required.", call. = FALSE)
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
set.seed(SEED)

# ---- settings ------------------------------------------------------------------------------------

DATE <- "2000-01-01T00:00:00+00:00"       # fixed and fictitious
DBH_HEIGHT_CM <- 115L                     # 130 cm minus the nominal stump of 15 cm
PROFILE_STEP <- 25L                       # cm between measured diameters (keeps the file small)
END_DIAMETER_MM <- 60                     # measured up to about this diameter

SPECIES <- data.frame(
  key = 1:3, name = c("Gran", "Furu", "Lauv"), id = c("EX-GRAN", "EX-FURU", "EX-LAUV"),
  taper = c("spruce", "pine", "birch"), n = c(400L, 190L, 20L),
  bark_a = c(3.18, 4.17, 0), bark_b = c(0.042, 0.0344, 0),
  dbh_median = c(220, 245, 130), dbh_sdlog = c(0.27, 0.23, 0.18), dbh_min = c(105, 125, 90), dbh_max = c(440, 440, 210),
  h_a = c(1.35, 1.55, 1.10), h_b = c(0.196, 0.206, 0.220), h_sd = c(1.4, 1.2, 1.2),
  stringsAsFactors = FALSE)

GRADE_NAMES <- c("Normal", "Nedklasset", "Kun energi")

# One product: price = base + d_step * min(diameter rank, d_cap) + l_step * length rank.
product <- function(key, id, species, name, group, method, adjustment, lengths, classes, class_max, min_top,
                    max_butt, top_pos, grades, base, d_step = 0, d_cap = 0, l_step = 0, demand = FALSE) {
  price <- outer(seq_along(classes) - 1L, seq_along(lengths) - 1L,
                 function(i, j) base + d_step * pmin(i, d_cap) + l_step * j)          # [diameter, length]
  dist <- matrix(0, length(classes), length(lengths))
  if (demand) for (i in seq_along(classes)) {
    peak <- 1 + (length(lengths) - 3) * (i - 1) / (length(classes) - 1)
    w <- exp(-((seq_along(lengths) - 1 - peak)^2) / (2 * 1.4^2))
    p <- 100 * w / sum(w); f <- floor(p)
    up <- order(-(p - f), seq_along(p))[seq_len(100 - sum(f))]; f[up] <- f[up] + 1
    dist[i, ] <- f
  }
  list(key = key, id = id, species = species, name = name, group = group, method = method, adjustment = adjustment,
       lengths = lengths, classes = classes, class_max = class_max, min_top = min_top, max_butt = max_butt,
       top_pos = top_pos, grades = grades, price = price, dist = dist, demand = demand,
       class_priced = method != "All diameters (solid volume)")
}
MM <- "Measured diameter in mm"; CM <- "Measured diameter rounded downwards to cm"
SOLID <- "All diameters (solid volume)"
PRODUCTS <- list(
  product(11L, "EX-SAG-GRAN", 1L, "Sagtømmer gran", "Tømmer", "Top", MM,
          lengths = seq(340, 520, 30), classes = c(seq(140, 300, 20), 340, 380), class_max = 550, min_top = 140,
          max_butt = 600, top_pos = 0, grades = 1L, base = 500, d_step = 20, d_cap = 8, l_step = 10, demand = TRUE),
  product(12L, "EX-MASSE-GRAN", 1L, "Massevirke gran", "Massevirke", SOLID, MM,
          lengths = seq(300, 540, 30), classes = 60, class_max = 600, min_top = 60, max_butt = 700, top_pos = 0,
          grades = 1:2, base = 340, l_step = 5),
  product(13L, "EX-ENERGI-GRAN", 1L, "Energivirke", "Energi", SOLID, MM,
          lengths = seq(200, 500, 50), classes = 40, class_max = 700, min_top = 40, max_butt = 800, top_pos = 0,
          grades = 1:3, base = 160),
  product(21L, "EX-SAG-FURU", 2L, "Sagtømmer furu", "Tømmer", "Calculated Norwegian mid", CM,
          lengths = seq(310, 520, 30), classes = c(seq(150, 275, 25), 300, 350), class_max = 500, min_top = 150,
          max_butt = 600, top_pos = 10, grades = 1L, base = 480, d_step = 30, d_cap = 6, l_step = 10, demand = TRUE),
  product(22L, "EX-MASSE-FURU", 2L, "Massevirke furu", "Massevirke", SOLID, MM,
          lengths = seq(300, 540, 30), classes = 60, class_max = 600, min_top = 60, max_butt = 700, top_pos = 0,
          grades = 1:2, base = 320, l_step = 5),
  product(23L, "EX-ENERGI-FURU", 2L, "Energivirke", "Energi", SOLID, MM,
          lengths = seq(200, 500, 50), classes = 40, class_max = 700, min_top = 40, max_butt = 800, top_pos = 0,
          grades = 1:3, base = 160),
  product(33L, "EX-ENERGI-LAUV", 3L, "Energivirke", "Energi", SOLID, MM,
          lengths = seq(200, 500, 50), classes = 40, class_max = 700, min_top = 40, max_butt = 800, top_pos = 0,
          grades = 1:3, base = 170))
UNCLASSIFIED <- 999999L

# The simulated operator.
OP_PRICE_SDLOG <- 0.13                    # disturbance of the price list the operator bucks by
OP_P_MANUAL    <- 0.07                    # chance that a log is chosen at random instead
OP_P_BUTT_OFF  <- 0.05                    # chance of a butt cut off by hand

# ---- stems ---------------------------------------------------------------------------------------

rtrunc_lnorm <- function(median, sdlog, lo, hi) {
  repeat { x <- stats::rlnorm(1L, log(median), sdlog); if (x >= lo && x <= hi) return(x) }
}

make_stem <- function(s) {
  dbh <- round(rtrunc_lnorm(s$dbh_median, s$dbh_sdlog, s$dbh_min, s$dbh_max))          # mm, over bark
  d_cm <- dbh / 10
  h <- max(8, round(1.3 + (d_cm / (s$h_a + s$h_b * d_cm))^2 + stats::rnorm(1L, 0, s$h_sd), 1))
  stump <- min(28, max(8, round(stats::rnorm(1L, 15, 4))))                             # cm above ground
  pos <- seq(0, floor((h * 100 - stump - 20) / PROFILE_STEP) * PROFILE_STEP, PROFILE_STEP)   # cm from the cut
  d <- 10 * taperNOR::taperNOR(h = (pos + stump) / 100, dbh = d_cm, h_top = h, sp = s$taper, with_bark = TRUE)
  noise <- as.numeric(stats::filter(stats::rnorm(length(pos), 0, 1.0), 0.6, method = "recursive"))
  d <- cummin(round(d * (1 + stats::rnorm(1L, 0, 0.015)) + noise))
  last <- which(d < END_DIAMETER_MM)[1L]
  if (!is.na(last)) { pos <- pos[seq_len(last - 1L)]; d <- d[seq_len(last - 1L)] }
  # a few broken tops: the profile stops where the stem is still thick
  if (s$key != 3L && dbh >= 270 && stats::runif(1L) < 0.06) {
    end <- max(which(d > 205))
    pos <- pos[seq_len(end)]; d <- d[seq_len(end)]
  }
  L <- max(pos)
  # grade sections: start positions (cm) and grades
  g10 <- function(x) as.integer(round(x / 10) * 10)
  gpos <- 0L; gval <- 1L
  if (s$key != 3L) {
    u <- stats::runif(1L)
    if (s$key == 1L && u < 0.08) { gpos <- c(0L, g10(stats::runif(1L, 80, 300))); gval <- c(3L, 1L) }        # rot in the butt
    else if (u < 0.17) { gpos <- c(0L, g10(stats::runif(1L, 200, 450))); gval <- c(2L, 1L) }                  # crooked butt
    if (stats::runif(1L) < 0.30) {                                                                            # knotty top
      from <- g10(L * stats::runif(1L, 0.45, 0.75))
      if (from > max(gpos) + 100L) { gpos <- c(gpos, from); gval <- c(gval, 2L) }
    }
  }
  at <- which(pos >= DBH_HEIGHT_CM)[1L]
  dbh_file <- round(stats::approx(pos, d, xout = DBH_HEIGHT_CM)$y)
  list(species = s$key, dbh = as.integer(dbh_file), pos = as.integer(pos), d = as.integer(d), gpos = gpos, gval = gval)
}

sp_of_stem <- sample(rep(SPECIES$key, SPECIES$n))            # species mixed in file order
stems <- lapply(sp_of_stem, function(k) make_stem(SPECIES[k, ]))

# ---- the operator --------------------------------------------------------------------------------

# Price volume (m3) of one log by the product's method (StanForD / Norwegian measuring rules).
price_volume <- function(p, f_ub, solid, a, b, len_class) {
  top <- f_ub(b - p$top_pos)
  if (p$method == "Top") {
    t <- if (p$adjustment == CM) floor(top / 10) * 10 else top
    round(pi * (t / 2)^2 * len_class / 1e8, 5)
  } else if (p$method == "Calculated Norwegian mid") {
    dt <- floor(top / 10) + 0.5; l <- len_class / 10                                   # cm, dm
    round(3.14 / 4 * ((dt + l / 20) / 10)^2 * l / 1000, 5)
  } else solid(a, b)
}

buck_stem_operator <- function(st, products) {
  s <- SPECIES[st$species, ]
  ub <- pmax(st$d - (s$bark_a + s$bark_b * st$d) * (s$bark_a > 0), 0)
  f_ob <- stats::approxfun(st$pos, st$d, rule = 2)
  f_ub <- stats::approxfun(st$pos, ub, rule = 2)
  end <- floor(max(st$pos) / 10) * 10
  grid <- seq(0, end, 10)
  cum <- c(0, cumsum(pi * (f_ub(grid[-1L]) / 2)^2 * 10 / 1e8))                         # 10 cm cylinders, top diameter
  solid <- function(a, b) { c1 <- stats::approx(grid, cum, xout = c(a, b), rule = 2)$y; round(c1[2L] - c1[1L], 5) }
  grade <- st$gval[findInterval(grid, st$gpos)]
  mine <- Filter(function(p) p$species == st$species, products)
  # candidates per start position
  cand <- lapply(seq_along(grid), function(i) {
    a <- grid[i]; out <- list()
    for (k in seq_along(mine)) {
      p <- mine[[k]]
      if (f_ub(a) > p$max_butt) next
      for (j in seq_along(p$lengths)) {
        b <- a + p$lengths[j]
        if (b > end) break
        top <- f_ub(b - p$top_pos)
        # (with a margin at the small end: a log starts a few cm higher than its grid position after over-length)
        if (f_ub(min(b - p$top_pos + 20, end)) < p$min_top + 1 || top > p$class_max) next
        if (!all(grade[i:(i + p$lengths[j] / 10 - 1)] %in% p$grades)) next
        cls <- max(which(p$classes <= floor(top / 10) * 10), 0L)
        if (cls == 0L) next
        v <- price_volume(p, f_ub, solid, a, b, p$lengths[j])
        out[[length(out) + 1L]] <- c(k, j, i + p$lengths[j] / 10, v * p$price[cls, j] * p$noise[cls, j])
      }
    }
    if (length(out)) do.call(rbind, out)
  })
  n <- length(grid); best <- numeric(n); choice <- integer(n)
  for (i in rev(seq_len(n - 1L))) {
    best[i] <- best[i + 1L]; choice[i] <- 0L                                          # 0: leave 10 cm
    m <- cand[[i]]
    if (!is.null(m)) {
      val <- m[, 4L] + best[m[, 3L]]
      if (max(val) > best[i] + 1e-9) { best[i] <- max(val); choice[i] <- which.max(val) }
    }
  }
  logs <- list(); i <- 1L; drift <- 0; waste_from <- NA
  add <- function(a, b, key, reason, pv) {
    logs[[length(logs) + 1L]] <<- list(key = key, a = a, b = b, reason = reason, pv = pv, sub = solid(a, b),
                                       top_ob = round(f_ob(b)), top_ub = round(f_ub(b)),
                                       mid_ob = round(f_ob((a + b) / 2)), mid_ub = round(f_ub((a + b) / 2)))
  }
  if (stats::runif(1L) < OP_P_BUTT_OFF && end > 600) {                                 # a defect cut off by hand
    len <- 10L * sample(2:6, 1L); add(0, len, UNCLASSIFIED, "Decay", 0); i <- 1L + len / 10L
  }
  while (i < n) {
    m <- cand[[i]]
    manual <- !is.null(m) && stats::runif(1L) < OP_P_MANUAL
    pick <- if (manual) sample.int(nrow(m), 1L) else choice[i]
    if (pick == 0L) {
      if (best[i] <= 0 && !manual) break                                               # only the top is left
      if (is.na(waste_from)) waste_from <- grid[i] + drift
      i <- i + 1L; next
    }
    if (!is.na(waste_from)) { add(waste_from, grid[i] + drift, UNCLASSIFIED, "Other manual", 0); waste_from <- NA }
    p <- mine[[m[pick, 1L]]]; len_class <- p$lengths[m[pick, 2L]]
    a <- grid[i] + drift
    over <- sample(0:3, 1L)
    if (a + len_class + over > end) over <- 0
    b <- a + len_class + over
    if (b > end) break
    add(a, b, p$key, if (manual) sample(c("Other manual", "Crook", "Sweep", "Grade break"), 1L) else "Automatic",
        price_volume(p, f_ub, solid, a, b, if (p$class_priced) len_class else b - a))
    drift <- drift + over
    i <- as.integer(m[pick, 3L])
  }
  logs
}

op_products <- lapply(PRODUCTS, function(p) {
  p$noise <- matrix(stats::rlnorm(length(p$price), 0, OP_PRICE_SDLOG), nrow(p$price))
  p
})
stem_logs <- lapply(stems, buck_stem_operator, products = op_products)

# ---- XML -----------------------------------------------------------------------------------------

el <- function(tag, ..., attr = "") paste0("<", tag, attr, ">", paste0(..., collapse = ""), "</", tag, ">")
num <- function(x) trimws(format(x, scientific = FALSE, trim = TRUE))
user_id <- function(tag, v) el(tag, v, attr = ' agency="Other"')

header <- el("HarvestedProductionHeader",
  el("SenderApplication", "optBuck example"), el("CreationDate", DATE), el("ModificationDate", DATE),
  el("ApplicationVersionCreated", "optBuck example"), el("ApplicationVersionModified", "optBuck example"),
  el("CountryCode", "578"))

machine_head <- paste0(
  el("MachineKey", "EXAMPLE"), user_id("MachineUserID", "Example"), el("MachineOwnerID", "Example"),
  el("MachineApplicationVersion", "optBuck example"), el("MachineBaseManufacturer", "Example"),
  el("MachineBaseModel", "Example"), "<MachineOwner></MachineOwner><LoggingContractor></LoggingContractor>",
  el("OperatorDefinition", el("OperatorKey", 1), user_id("OperatorUserID", "Example")))

species_xml <- vapply(seq_len(nrow(SPECIES)), function(i) {
  s <- SPECIES[i, ]
  bark <- if (s$bark_a > 0)
    el("BarkFunction", el("SwedishZacco", el("ConstantA", num(s$bark_a)), el("FactorB", num(s$bark_b))),
       attr = ' barkFunctionCategory="Swedish Zacco" modificationRestricted="false"')
  else '<BarkFunction barkFunctionCategory="None" modificationRestricted="false"></BarkFunction>'
  el("SpeciesGroupDefinition",
     el("SpeciesGroupModificationDate", DATE), user_id("SpeciesGroupUserID", s$id), el("SpeciesGroupName", s$name),
     el("DBHHeight", DBH_HEIGHT_CM, attr = ' modificationRestricted="false"'),
     el("Grades", el("StartGrade", 1),
        paste0(vapply(seq_along(GRADE_NAMES), function(g) el("Grade", el("GradeNumber", g), el("GradeName", GRADE_NAMES[g])), ""), collapse = ""),
        attr = ' modificationRestricted="false"'),
     bark, el("SpeciesGroupKey", s$key))
}, "")

product_xml <- vapply(PRODUCTS, function(p) {
  cells <- expand.grid(i = seq_along(p$classes), j = seq_along(p$lengths))
  items <- sprintf(paste0('<ProductMatrixItem diameterClassLowerLimit="%d" lengthClassLowerLimit="%d"><Price>%d</Price>',
                          '<Distribution>%d</Distribution><Limitation>0</Limitation><BuckingCriteria>No limit</BuckingCriteria>',
                          '</ProductMatrixItem>'),
                   as.integer(p$classes[cells$i]), as.integer(p$lengths[cells$j]),
                   as.integer(p$price[cbind(cells$i, cells$j)]), as.integer(p$dist[cbind(cells$i, cells$j)]))
  el("ProductDefinition", el("ProductKey", p$key), el("ClassifiedProductDefinition",
    el("ProductName", p$name), el("ModificationDate", DATE), el("ProductGroupName", p$group),
    el("DiameterDefinition",
      el("DiameterClasses",
         paste0("<DiameterClass><DiameterClassLowerLimit>", p$classes, "</DiameterClassLowerLimit></DiameterClass>", collapse = ""),
         el("DiameterClassMAX", p$class_max), el("DiameterClassAdjustment", "DiameterClassAdjustment1"),
         el("DiameterUnderBark", "true"), attr = ' diameterClassCategory="Top"'),
      el("DiameterMINTop", p$min_top), el("DiameterMAXButt", p$max_butt), el("DiameterTopPosition", p$top_pos),
      attr = ' modificationRestricted="false"'),
    el("LengthDefinition", el("LengthClassAdjustment", "LengthClassAdjustment1"),
      paste0("<LengthClass><LengthClassLowerLimit>", p$lengths, "</LengthClassLowerLimit><LengthClassMargin>0</LengthClassMargin></LengthClass>", collapse = ""),
      el("LengthClassMAX", max(p$lengths) + 20), attr = ' modificationRestricted="false"'),
    el("PriceDefinition", el("VolumeDiameterAdjustment", p$adjustment),
      el("VolumeDiameterCategory", p$method, attr = sprintf(' volumeDiameterTopPosition="%d"', as.integer(p$top_pos))),
      el("VolumeLengthCategory", if (p$class_priced) "Length as defined in LengthClasses" else "Physical length cm"),
      el("VolumeUnderBark", "true"), attr = ' modificationRestricted="false"'),
    el("ManualFreeBuck", "false"), el("TopLogFreeBuck", "false"), el("ProductCondition", "Buck always"),
    el("PermittedGradesDefinition", paste0("<PermittedGradeNumber>", p$grades, "</PermittedGradeNumber>", collapse = ""),
      attr = ' modificationRestricted="false"'),
    el("LengthDistributionDefinition", el("DistributionAllowed", if (p$demand) "true" else "false"),
      el("DistributionCategory", "Volume of logs"), el("MAXDeviation", 0), el("DistributionWithinProduct", "true"),
      attr = ' modificationRestricted="false"'),
    el("LimitationDefinition", el("LimitationCategory", "No limitation"), el("LimitationResult", "No action"),
      attr = ' modificationRestricted="false"'),
    el("ProductMatrixes", paste0(items, collapse = ""),
      attr = paste0(' modificationRestrictedPrice="false" modificationRestrictedDistribution="false"',
                    ' modificationRestrictedLimitation="false" modificationRestrictedBuckingCriteria="false"',
                    ' modificationRestrictedLogColorMarking="false"')),
    user_id("ProductUserID", p$id), el("SpeciesGroupKey", p$species)))
}, "")
unclassified_xml <- el("ProductDefinition", el("ProductKey", UNCLASSIFIED),
                       el("UnclassifiedProductDefinition", el("ProductName", "Unclassified")))

object_xml <- el("ObjectDefinition", user_id("ObjectUserID", "Example"), el("ObjectName", "Example"),
                 el("ObjectModificationDate", DATE), el("ForestCertification", "None"), el("ObjectKey", 1), el("StartDate", DATE))

volume <- function(cat, v) sprintf('<LogVolume logVolumeCategory="%s" logMeasurementCategory="Machine">%.4f</LogVolume>', cat, v)
diam <- function(cat, v) sprintf('<LogDiameter logDiameterCategory="%s">%d</LogDiameter>', cat, as.integer(max(1, v)))
log_xml <- function(l, k) el("Log", el("LogKey", k), el("ProductKey", l$key), volume("m3 (price)", l$pv), volume("m3sub", l$sub),
  el("CuttingCategory", el("CuttingReason", l$reason)),
  el("LogMeasurement", diam("Mid ob", l$mid_ob), diam("Mid ub", l$mid_ub), diam("Top ob", l$top_ob), diam("Top ub", l$top_ub),
     el("LogLength", as.integer(l$b - l$a)), attr = ' logMeasurementCategory="Machine"'))

stem_xml <- vapply(seq_along(stems), function(i) {
  st <- stems[[i]]; lg <- stem_logs[[i]]
  if (!length(lg)) stop("Stem ", i, " has no log.", call. = FALSE)
  el("Stem", el("StemKey", i), el("ObjectKey", 1), el("SpeciesGroupKey", st$species), el("OperatorKey", 1),
     el("StemNumber", i), el("ProcessingCategory", "SingleTreeProcessing"),
     el("SingleTreeProcessedStem",
        el("DBH", st$dbh), el("ReferenceDiameter", st$dbh, attr = sprintf(' referenceDiameterHeight="%d"', DBH_HEIGHT_CM)),
        paste0(sprintf('<StemGrade><GradeValue gradeStartPosition="%d">%d</GradeValue></StemGrade>', st$gpos, st$gval), collapse = ""),
        el("StemDiameters", el("DiameterMeasuredStartHeight", 0), el("DiameterMeasuredEndHeight", max(st$pos)),
           paste0(sprintf('<DiameterValue diameterPosition="%d" diameterMeasurementCategory="Average">%d</DiameterValue>', st$pos, st$d), collapse = ""),
           attr = ' diameterCategory="Over bark"'),
        paste0(vapply(seq_along(lg), function(k) log_xml(lg[[k]], k), ""), collapse = "")))
}, "")

lines <- c('<?xml version="1.0" encoding="UTF-8"?>',
  paste0('<HarvestedProduction messageType="hpr" areaUnit="ha" diameterUnit="mm" lengthUnit="cm" volumeUnit="m3" ',
         'weightUnit="kg" version="3.1" versionDate="2015-02-06" xmlns="urn:skogforsk:stanford2010">'),
  "<!-- Fully synthetic example file of the R package optBuck (data-raw/make_example_hpr.R). No real data. -->",
  header,
  '<Machine machineCategory="Harvester">', machine_head, species_xml, product_xml, unclassified_xml, object_xml,
  stem_xml, "</Machine>", "</HarvestedProduction>")
con <- file(OUT, "wb")
writeBin(charToRaw(enc2utf8(paste0(paste(lines, collapse = "\n"), "\n"))), con)
close(con)
cat(sprintf("Wrote %s: %d stems, %d logs, %d bytes.\n", basename(OUT), length(stems),
            sum(lengths(stem_logs)), as.integer(file.size(OUT))))
