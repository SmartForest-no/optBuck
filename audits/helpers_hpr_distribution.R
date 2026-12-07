# ==============================================================================
# audits/helpers_hpr_distribution.R
#
# Purpose : An independent reading of the demand matrices of a .hpr from its XML
#           (not the import's code), for audit 33 check 12. Needs the package
#           loaded (pkgload::load_all()).
# ==============================================================================

# Per product of a .hpr: DistributionAllowed / Category / WithinProduct /
# MAXDeviation and the cells of its ProductMatrixes (d_mm, l_cm, price,
# criteria, dist). Only the definitions (the bytes before the first stem) are
# parsed. Returns list(products (data.frame), cells (list by ProductKey)).
read_hpr_distribution <- function(path) {
  pre <- .hpr_prefix(path)
  doc <- xml2::read_xml(.hpr_close_tags(pre$bytes))
  xml2::xml_ns_strip(doc)
  prods <- xml2::xml_find_all(doc, "//ProductDefinition[ClassifiedProductDefinition]")
  txt <- function(n, xp) { x <- xml2::xml_find_first(n, xp); if (inherits(x, "xml_missing")) NA_character_ else trimws(xml2::xml_text(x)) }
  info <- list(); cells <- list()
  for (p in prods) {
    cp <- xml2::xml_find_first(p, "./ClassifiedProductDefinition")
    key <- txt(p, "./ProductKey")
    ld <- "./LengthDistributionDefinition"
    items <- xml2::xml_find_all(cp, "./ProductMatrixes/ProductMatrixItem")
    num <- function(x) suppressWarnings(as.numeric(x))
    cells[[key]] <- data.frame(
      d_mm = num(xml2::xml_attr(items, "diameterClassLowerLimit")),
      l_cm = num(xml2::xml_attr(items, "lengthClassLowerLimit")),
      price = num(xml2::xml_text(xml2::xml_find_first(items, "./Price"))),
      criteria = trimws(xml2::xml_text(xml2::xml_find_first(items, "./BuckingCriteria"))),
      dist = num(xml2::xml_text(xml2::xml_find_first(items, "./Distribution"))),
      stringsAsFactors = FALSE)
    cells[[key]]$avail <- !is.na(cells[[key]]$price) & !cells[[key]]$criteria %in% HPR_UNAVAILABLE
    info[[key]] <- data.frame(
      key = key, product = txt(cp, "./ProductName"), group = txt(cp, "./ProductGroupName"),
      DistributionAllowed = txt(cp, paste0(ld, "/DistributionAllowed")),
      DistributionCategory = txt(cp, paste0(ld, "/DistributionCategory")),
      DistributionWithinProduct = txt(cp, paste0(ld, "/DistributionWithinProduct")),
      MAXDeviation = num(txt(cp, paste0(ld, "/MAXDeviation"))), stringsAsFactors = FALSE)
  }
  list(products = do.call(rbind, info), cells = cells)
}
