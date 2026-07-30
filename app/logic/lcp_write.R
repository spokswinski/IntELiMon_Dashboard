# app/logic/lcp_write.R
#
# Writing the FARSITE/FlamMap .lcp and its companion .prj.

box::use(
  sf[gdal_utils, st_crs, st_point, st_sf, st_sfc, st_write],
  terra,
  app/logic/lcp_constants[LCP_BANDS, LCP_NODATA],
)

#' Write an ESRI-flavoured .prj beside the .lcp.
#'
#' LCP carries no internal CRS; FlamMap and the GDAL driver both look for a
#' sibling .prj in ESRI pseudo-OGC WKT. sf's Shapefile driver emits exactly that
#' flavour, so we round-trip a throwaway point layer to obtain it. WKT2 is the
#' fallback, which ArcGIS reads but older FlamMap builds may not.
#' @export
write_prj <- function(crs_obj, prj_path) {
  ok <- FALSE
  try({
    tmpdir <- file.path(tempdir(), paste0("prj_", as.integer(Sys.time())))
    dir.create(tmpdir, showWarnings = FALSE, recursive = TRUE)
    pt <- st_sf(id = 1L, geometry = st_sfc(st_point(c(0, 0)), crs = st_crs(crs_obj)))
    suppressWarnings(st_write(pt, file.path(tmpdir, "crs.shp"),
                              quiet = TRUE, delete_dsn = TRUE))
    if (file.exists(file.path(tmpdir, "crs.prj"))) {
      file.copy(file.path(tmpdir, "crs.prj"), prj_path, overwrite = TRUE)
      ok <- TRUE
    }
  }, silent = TRUE)
  if (!ok) writeLines(st_crs(crs_obj)$wkt, prj_path)
  prj_path
}


#' Write the 8-band stack as a genuine FARSITE/FlamMap .lcp.
#'
#' GDAL's LCP driver is CreateCopy-only, so we stage an Int16 GeoTIFF and
#' translate. The driver performs NO scaling -- the unit options below only
#' declare what the values already are, which is why every conversion happens
#' upstream in lcp_fuels.
#' @export
write_lcp <- function(lf, out_lcp,
                      description       = "IntELiMon lidar-normalized landscape",
                      has_custom_models = TRUE) {

  if (!all(LCP_BANDS %in% names(lf)))
    stop("Missing bands for LCP: ", paste(setdiff(LCP_BANDS, names(lf)), collapse = ", "))

  stack <- terra$as.int(round(lf[[LCP_BANDS]]))

  res <- terra$res(stack)
  if (!isTRUE(all.equal(res[1], res[2], tolerance = 1e-6)))
    stop("LCP requires square cells; got ", res[1], " x ", res[2])

  ext <- terra$ext(stack)
  ctr <- terra$project(
    terra$vect(cbind(mean(ext[1:2]), mean(ext[3:4])), crs = terra$crs(stack)),
    "EPSG:4326")
  latitude <- as.integer(round(terra$crds(ctr)[1, 2]))

  tmp_tif <- tempfile(fileext = ".tif")
  terra$writeRaster(stack, tmp_tif, datatype = "INT2S",
                    NAflag = LCP_NODATA, overwrite = TRUE)

  gdal_utils(
    util = "translate", source = tmp_tif, destination = out_lcp,
    options = c(
      "-of", "LCP", "-ot", "Int16",
      "-co", "LINEAR_UNIT=METER",
      "-co", paste0("LATITUDE=", latitude),
      "-co", "ELEVATION_UNIT=METERS",
      "-co", "SLOPE_UNIT=DEGREES",
      "-co", "ASPECT_UNIT=AZIMUTH_DEGREES",
      "-co", paste0("FUEL_MODEL_OPTION=",
                    if (has_custom_models) "CUSTOM_AND_NO_FILE"
                    else "NO_CUSTOM_AND_NO_FILE"),
      "-co", "CANOPY_COV_UNIT=PERCENT",
      "-co", "CANOPY_HT_UNIT=METERS_X_10",
      "-co", "CBH_UNIT=METERS_X_10",
      "-co", "CBD_UNIT=KG_PER_CUBIC_METER_X_100",
      "-co", paste0("DESCRIPTION=", substr(description, 1, 500))
    )
  )

  prj <- sub("\\.lcp$", ".prj", out_lcp)
  if (!file.exists(prj)) write_prj(terra$crs(stack), prj)
  c(lcp = out_lcp, prj = prj)
}
