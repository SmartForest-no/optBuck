# Price volume of a log for each volume method of a product.

# Price-volume methods (ProductData$VolumeDiameterCategory).
VOLUME_METHODS <- c("Top cylinder", "Top", "All diameters (solid volume)",
                    "Calculated Norwegian mid", "Mid")

# ProductData$VolumeDiameterAdjustment values.
VOLUME_ROUND_DOWN_CM <- "Measured diameter rounded downwards to cm"
VOLUME_DIAMETER_ADJUSTMENTS <- c("None", VOLUME_ROUND_DOWN_CM)

# The diameter rounding of each volume method (fixed per method):
# Top cylinder, Top, Norwegian mid and Mid round down
# to whole cm; solid volume never rounds.
volume_rounding <- function(method) {
  ifelse(as.character(method) == "All diameters (solid volume)", "None", VOLUME_ROUND_DOWN_CM)
}

# The diameter rounding of each product: the product's own VolumeDiameterAdjustment (from the
# .hpr/.pin file) where it has one, else the method's default; solid volume never rounds.
volume_adjustment_of <- function(method, stored = NA) {
  d <- volume_rounding(method)
  st <- as.character(stored); ok <- !is.na(st) & st %in% VOLUME_DIAMETER_ADJUSTMENTS
  out <- ifelse(ok, st, d)
  ifelse(as.character(method) == "All diameters (solid volume)", "None", out)
}

# Short labels of the volume methods for compact tables.
VOLUME_METHOD_SHORT <- c("Top cylinder" = "Top cylinder", "Top" = "Top (frustum)",
                         "All diameters (solid volume)" = "Solid volume",
                         "Calculated Norwegian mid" = "Norwegian mid", "Mid" = "Mid")

# Frustum / Norwegian mid taper: 1 cm per metre = 0.1 mm per cm of length.
VOLUME_TAPER_MM_PER_CM <- 0.1

# The Maalereglement's pi for Norwegian mid (reproduces the official
# volume); the other methods use pi.
VOLUME_NORWEGIAN_PI <- 3.14


# Price volume (m3) of logs, vectorised over logs of one product.
#
# @param method      One of VOLUME_METHODS.
# @param top_d_mm    Measuring top diameter (mm).
# @param length_cm   Log length (cm).
# @param start_pos,stop_pos Log positions (cm); used by solid volume only.
# @param solid_vol   function(start, stop) from section_volume_fun() on the
#                    product's diameter series; used by solid volume only.
# @param adjustment  VolumeDiameterAdjustment (NA/NULL = "None").
# @param mid_d_mm    Diameter (mm) at the middle of the log; Mid only.
# @return Numeric vector (m3). NA where the measuring diameter (top, or mid
#   for Mid) is NA or <= 0 (formula methods).
price_volume_m3 <- function(method, top_d_mm, length_cm,
                            start_pos = NULL, stop_pos = NULL,
                            solid_vol = NULL, adjustment = "None",
                            mid_d_mm = NULL) {
  if (length(method) != 1L || !method %in% VOLUME_METHODS)
    stop("Unknown volume method '", paste(method, collapse = ", "),
         "' (expected one of: ", paste(VOLUME_METHODS, collapse = ", "), ").")
  if (method == "All diameters (solid volume)") {
    if (is.null(solid_vol)) stop("Solid volume needs solid_vol().")
    return(solid_vol(start_pos, stop_pos))
  }
  round_down <- !is.null(adjustment) && length(adjustment) == 1L &&
    !is.na(adjustment) && adjustment == VOLUME_ROUND_DOWN_CM
  if (method == "Mid") {
    if (is.null(mid_d_mm)) stop("Mid needs mid_d_mm (the diameter at the middle of the log).")
    dm <- if (round_down) floor(mid_d_mm / 10) * 10 else mid_d_mm
    v  <- pi * (dm / 2)^2 * length_cm / 1e8
    return(ifelse(!is.na(mid_d_mm) & dm > 0, round(v, 5), NA_real_))
  }
  dt <- if (round_down || method == "Calculated Norwegian mid")
    floor(top_d_mm / 10) * 10 else top_d_mm
  L  <- length_cm
  v <- switch(method,
    "Top cylinder" = pi * (dt / 2)^2 * L / 1e8,
    "Top" = {
      db <- dt + VOLUME_TAPER_MM_PER_CM * L
      pi * L * (dt^2 + dt * db + db^2) / 12 / 1e8
    },
    "Calculated Norwegian mid" = {
      dmid <- dt + 5 + VOLUME_TAPER_MM_PER_CM * L / 2
      VOLUME_NORWEGIAN_PI / 4 * dmid^2 * L / 1e8
    })
  ifelse(!is.na(top_d_mm) & dt > 0, round(v, 5), NA_real_)
}
