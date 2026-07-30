# app/logic/lcp_constants.R
#
# Format constants, unit conversions and fuel model defaults for the LCP tool.

box::use(
  data.table[data.table],
)

#' LFPS product codes, in GDAL LCP band order with EVT appended.
#' EVT is the normalization key only -- it is never written to the LCP.
#' @export
lcp_products <- function(fbfm = c("240FBFM40", "240FBFM13")) {
  fbfm <- match.arg(fbfm)
  c(
    elevation = "ELEV2020",
    slope     = "SLPD2020",
    aspect    = "ASP2020",
    fuel      = fbfm,
    cc        = "240CC",
    ch        = "240CH",
    cbh       = "240CBH",
    cbd       = "240CBD",
    evt       = "240EVT"
  )
}

#' @export
LCP_BANDS <- c("elevation", "slope", "aspect", "fuel", "cc", "ch", "cbh", "cbd")

#' @export
LCP_CANOPY_BANDS <- c("cc", "ch", "cbh", "cbd")

#' @export
LCP_NODATA <- -9999L

#' Canopy metric -> LANDFIRE band, with conversion into LANDFIRE's native
#' integer units. Ratios are only valid if both sides share units.
#' @export
LCP_SCAN_MAP <- list(
  cc  = list(col = "canopyCover", to_lf = function(x) x * 100, range = c(0, 100)),
  ch  = list(col = "MaxTH",       to_lf = function(x) x * 10,  range = c(0, 5000)),
  cbh = list(col = "CBH",         to_lf = function(x) x * 10,  range = c(0, 1000)),
  cbd = list(col = "LF_CBD",      to_lf = function(x) x * 1,   range = c(0, 4500))
)

#' Surface fuel inputs for the custom models. Candidates are checked in order,
#' so the tool adapts to whatever the Fuel Tool actually emits. Add your column
#' names here rather than renaming upstream.
#' @export
LCP_FUEL_INPUTS <- list(
  onehr     = c("onehrmod", "onehr", "OneHr", "load_1h"),
  tenhr     = c("tenhrmod", "tenhr", "TenHr", "load_10h"),
  hundredhr = c("hundredhrmod", "hundredhr", "HundredHr", "load_100h"),
  liveherb  = c("liveherbmod", "liveherb", "LiveHerb", "load_herb"),
  livewoody = c("livewoodymod", "livewoody", "LiveWoody", "load_woody"),
  depth     = c("MFBDmod", "MFBD", "fuelbeddepth", "FuelBedDepth"),
  litterht  = c("litterhtmod", "litterht", "LitterHt", "litter_depth")
)

#' .fmd is written METRIC: loadings tonnes/ha, depth cm, SAV 1/cm, heat kJ/kg.
#' Metric equivalents of the Scott & Burgan (2005) values per broad lifeform.
#'
#' STARTING VALUES, not measurements. SAV, moisture of extinction and heat
#' content are not derivable from lidar. They drive spread rate strongly --
#' override per EVT where you have local data.
#' @export
LCP_FM_DEFAULTS <- data.table(
  lifeform  = c("timber", "shrub", "grass", "timber_understory"),
  sav_1h    = c(65.6,     57.4,    72.2,    62.3),    # 1/cm (2000/1750/2200/1900 per ft)
  sav_herb  = c(59.1,     59.1,    59.1,    59.1),    # 1/cm (1800 per ft)
  sav_woody = c(52.5,     52.5,    52.5,    52.5),    # 1/cm (1600 per ft)
  xtmoist   = c(25L,      20L,     15L,     25L),     # percent
  heat_dead = c(18600L,   18600L,  18600L,  18600L),  # kJ/kg (~8000 BTU/lb)
  heat_live = c(18600L,   18600L,  18600L,  18600L)
)

#' Loading conversions into tonnes/hectare (== Mg/ha).
#' @export
LCP_LOAD_CONV <- c("Mg/ha" = 1, "t/ha" = 1, "tons/acre" = 2.24170, "kg/m2" = 10)

#' Depth conversions into centimetres.
#' @export
LCP_DEPTH_CONV <- c("m" = 100, "cm" = 1, "ft" = 30.48)

#' FlamMap accepts 1-256 outside the standard set, but the docs recommend 14-89
#' to avoid colliding with future standard models.
#' @export
LCP_CUSTOM_FM_RANGE <- 14:89
