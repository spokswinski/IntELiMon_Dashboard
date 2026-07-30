# app/logic/lcp_landfire.R
#
# LFPS retrieval, AOI handling, and EVT-level canopy normalization.

box::use(
  data.table[as.data.table, rbindlist, ":="],
  sf[st_area, st_as_sfc, st_bbox, st_transform],
  terra,
  utils[unzip],
  rlandfire[landfireAPIv2],
  app/logic/lcp_constants[LCP_CANOPY_BANDS, LCP_NODATA, LCP_SCAN_MAP, lcp_products],
)

#' Convert a leaflet-drawn feature into an LFPS-ready AOI vector.
#' Returns c(xmin, ymin, xmax, ymax) in WGS84 decimal degrees.
#' @export
aoi_from_feature <- function(feature) {
  if (is.null(feature)) stop("No AOI feature supplied.")
  coords <- feature$geometry$coordinates[[1]]
  lng <- vapply(coords, function(p) as.numeric(p[[1]]), numeric(1))
  lat <- vapply(coords, function(p) as.numeric(p[[2]]), numeric(1))
  c(min(lng), min(lat), max(lng), max(lat))
}

#' @export
aoi_acres <- function(aoi) {
  bb <- st_as_sfc(st_bbox(
    c(xmin = aoi[1], ymin = aoi[2], xmax = aoi[3], ymax = aoi[4]), crs = 4326))
  as.numeric(st_area(st_transform(bb, 5070))) / 4046.856
}


#' Download the nine layers from LFPS and return a named SpatRaster.
#'
#' LFPS v2 requires an email with every request; it comes from app state.
#' @export
fetch_landfire <- function(aoi, email,
                           fbfm       = "240FBFM40",
                           projection = 5070,   # CONUS Albers: 30 m square cells
                           resolution = 30,
                           max_time   = 1200) {

  if (!nzchar(email %||% "") || !grepl("@", email, fixed = TRUE))
    stop("LFPS v2 requires a valid email address. Set one under Settings in the navbar.")

  prods <- lcp_products(fbfm)

  resp <- landfireAPIv2(
    products   = unname(prods),
    aoi        = as.character(aoi),
    email      = email,
    projection = projection,
    resolution = resolution,
    max_time   = max_time,
    verbose    = FALSE
  )

  if (is.null(resp$path) || !file.exists(resp$path))
    stop("LFPS returned no data. Check the AOI size and try again.")

  exdir <- file.path(tempdir(), paste0("lf_", as.integer(Sys.time())))
  dir.create(exdir, showWarnings = FALSE, recursive = TRUE)
  unzip(resp$path, exdir = exdir)

  tif <- list.files(exdir, pattern = "\\.tif$", full.names = TRUE, recursive = TRUE)
  if (!length(tif)) stop("No GeoTIFF found in the LFPS response.")

  lf <- terra$rast(tif[1])
  if (terra$nlyr(lf) != length(prods))
    stop(sprintf("Expected %d bands from LFPS, got %d.", length(prods), terra$nlyr(lf)))

  # LANDFIRE ships EVT and FBFM as categorical rasters, so terra reports the
  # category INDEX rather than the map code. Dropping levels restores the raw
  # integers -- without this every EVT match below silently mismatches.
  suppressWarnings(try(terra$`levels<-`(lf, NULL), silent = TRUE))

  names(lf) <- names(prods)
  lf
}


#' Plausibility check that LFPS returned bands in the order requested.
#' @export
check_band_order <- function(lf) {
  msgs <- character(0)
  chk <- function(band, lo, hi, label) {
    if (!band %in% names(lf)) return(invisible(NULL))
    rng <- terra$minmax(lf[[band]])
    v <- rng[!is.na(rng) & rng > LCP_NODATA]
    if (length(v) && (max(v) > hi || min(v) < lo))
      msgs <<- c(msgs, sprintf("%s band outside expected range [%s, %s]: observed %s-%s",
                               label, lo, hi, min(v), max(v)))
  }
  chk("slope",  0,    90,   "Slope")
  chk("aspect", 0,    360,  "Aspect")
  chk("cc",     0,    100,  "Canopy cover")
  chk("evt",    3000, 9999, "EVT")
  msgs
}


#' Normalize canopy bands to the scan targets, EVT by EVT.
#'
#'     factor_e = target_e / mean(LANDFIRE pixels where EVT == e)
#'
#' Each pixel of that EVT is multiplied by factor_e, so the AOI's within-EVT
#' mean matches the lidar while LANDFIRE's spatial texture survives. Unsampled
#' EVTs keep native values. mode = "replace" flattens each EVT to its target.
#'
#' @param zero_is_nonveg treat zero-valued canopy pixels as genuinely non-canopy:
#'   excluded from the reference mean and left at zero. Including them deflates
#'   the denominator and inflates factors in mixed EVTs.
#' @export
normalize_by_evt <- function(lf, targets,
                             mode           = c("ratio", "replace"),
                             zero_is_nonveg = TRUE,
                             factor_limits  = c(0.1, 10)) {

  mode <- match.arg(mode)
  targets <- as.data.table(targets)
  if (!"evt" %in% names(lf)) stop("EVT band missing -- cannot normalize by EVT.")

  evt <- lf[["evt"]]
  report <- list()

  for (band in LCP_CANOPY_BANDS) {
    if (!band %in% names(lf) || !band %in% names(targets)) next
    if (all(is.na(targets[[band]]))) next

    r <- lf[[band]]
    r_valid <- terra$ifel(r <= if (zero_is_nonveg) 0 else LCP_NODATA, NA, r)

    zs <- terra$zonal(r_valid, evt, fun = "mean", na.rm = TRUE)
    names(zs) <- c("LF_EVT", "lf_mean")
    zs <- as.data.table(zs)
    zs[, LF_EVT := as.integer(as.character(LF_EVT))]

    tg <- targets[, .(LF_EVT = as.integer(LF_EVT), target = get(band))][!is.na(target)]
    j  <- merge(tg, zs, by = "LF_EVT", all.x = TRUE)

    if (mode == "ratio") {
      j[, factor := target / lf_mean]
      j[!is.finite(factor), factor := NA_real_]
      j[, factor := pmin(pmax(factor, factor_limits[1]), factor_limits[2])]
      applied <- j[!is.na(factor)]
      r_new <- if (nrow(applied)) {
        fac_r <- terra$classify(evt, cbind(applied$LF_EVT, applied$factor), others = 1)
        terra$ifel(r > 0, r * fac_r, r)
      } else r
    } else {
      applied <- j[!is.na(target)]
      r_new <- if (nrow(applied)) {
        rep_r <- terra$classify(evt, cbind(applied$LF_EVT, applied$target), others = NA)
        terra$ifel(is.na(rep_r), r, rep_r)
      } else r
    }

    spec  <- LCP_SCAN_MAP[[band]]
    r_new <- terra$clamp(r_new, spec$range[1], spec$range[2], values = TRUE)
    r_new <- terra$ifel(r <= LCP_NODATA, LCP_NODATA, r_new)

    lf[[band]] <- terra$as.int(round(r_new))
    j[, band := band]
    report[[band]] <- j
  }

  list(raster = lf, report = rbindlist(report, fill = TRUE))
}


#' Stamp custom fuel model numbers onto the FBFM band, by EVT.
#' EVTs without a custom model keep native LANDFIRE FBFM, so the landscape stays
#' a valid mix of standard and custom models.
#' @export
assign_custom_models <- function(lf, models) {
  m <- as.data.table(models)
  if (!nrow(m)) return(lf)
  new_fm <- terra$classify(lf[["evt"]],
                           cbind(as.integer(m$LF_EVT), as.integer(m$fm_num)),
                           others = NA)
  lf[["fuel"]] <- terra$as.int(terra$ifel(is.na(new_fm), lf[["fuel"]], new_fm))
  lf
}

#' @export
evt_codes_present <- function(lf) {
  sort(unique(stats::na.omit(terra$unique(lf[["evt"]])[[1]])))
}

`%||%` <- function(a, b) if (is.null(a)) b else a
