# app/logic/lcp_fuels.R
#
# Per-EVT fuel targets and custom fuel model (.fmd) construction.
#
# NOTE on box + data.table: `:=` is exported by data.table and must be imported
# explicitly here, otherwise assignment-by-reference fails inside a box module.
# `.N` and `.SD` are special symbols evaluated inside data.table's own frame and
# need no import.

box::use(
  data.table[as.data.table, copy, fifelse, setnames, setorder, ":="],
  stats[median],
  app/logic/lcp_constants[
    LCP_SCAN_MAP, LCP_FUEL_INPUTS, LCP_FM_DEFAULTS,
    LCP_LOAD_CONV, LCP_DEPTH_CONV, LCP_CUSTOM_FM_RANGE
  ],
)

pick_col <- function(dt, candidates) {
  hit <- intersect(candidates, names(dt))
  if (length(hit)) hit[1] else NA_character_
}

#' Build the per-EVT target table driving normalization and fuel models.
#'
#' @param scan_fuels ACTIVE fuel table (modeled / user / landfire-edited), one
#'   row per scan. Needs `scan_name` plus whatever canopy and loading columns
#'   are available.
#' @param metrics_dt the metrics table from app state, for LF_EVT lookup.
#' @export
evt_targets <- function(scan_fuels,
                        metrics_dt,
                        agg         = c("mean", "median"),
                        load_units  = "tons/acre",
                        depth_units = "m") {

  agg <- match.arg(agg)
  aggfun <- if (agg == "mean") function(x) mean(x, na.rm = TRUE)
            else               function(x) median(x, na.rm = TRUE)

  scan_fuels <- as.data.table(scan_fuels)

  if (!"scan_name" %in% names(scan_fuels))
    stop("Fuel table is missing scan_name -- cannot match scans to EVT.")
  if (is.null(metrics_dt) || !"LF_EVT" %in% names(metrics_dt))
    stop("LF_EVT not found in metrics. Load scans before building an LCP.")
  if (!load_units %in% names(LCP_LOAD_CONV))
    stop("Unknown loading units: ", load_units)
  if (!depth_units %in% names(LCP_DEPTH_CONV))
    stop("Unknown depth units: ", depth_units)

  evt_lookup <- unique(as.data.table(metrics_dt)[, .(scan_name, LF_EVT)])[!is.na(LF_EVT)]

  dt <- merge(scan_fuels, evt_lookup, by = "scan_name", all.x = TRUE)
  n_dropped <- dt[is.na(LF_EVT), .N]
  dt <- dt[!is.na(LF_EVT)]
  if (!nrow(dt)) stop("No scans carry a usable LF_EVT. Cannot normalize.")

  out <- dt[, .(n_scans = .N, scan_names = paste(scan_name, collapse = "; ")),
            by = LF_EVT]

  # ---- canopy targets, in LANDFIRE units ------------------------------------
  for (band in names(LCP_SCAN_MAP)) {
    spec <- LCP_SCAN_MAP[[band]]
    if (!spec$col %in% names(dt)) { out[, (band) := NA_real_]; next }
    a <- dt[, .(v = aggfun(get(spec$col))), by = LF_EVT]
    a[, v := spec$to_lf(v)]
    a[!is.finite(v), v := NA_real_]
    a[, v := pmin(pmax(v, spec$range[1]), spec$range[2])]
    out <- merge(out, a, by = "LF_EVT", all.x = TRUE)
    setnames(out, "v", band)
  }

  # ---- surface fuel inputs, converted to .fmd metric units ------------------
  lconv <- unname(LCP_LOAD_CONV[load_units])
  dconv <- unname(LCP_DEPTH_CONV[depth_units])

  for (fld in names(LCP_FUEL_INPUTS)) {
    col <- pick_col(dt, LCP_FUEL_INPUTS[[fld]])
    if (is.na(col)) { out[, (fld) := NA_real_]; next }
    a <- dt[, .(v = aggfun(get(col))), by = LF_EVT]
    a[, v := v * if (fld %in% c("depth", "litterht")) dconv else lconv]
    a[!is.finite(v) | v < 0, v := NA_real_]
    out <- merge(out, a, by = "LF_EVT", all.x = TRUE)
    setnames(out, "v", fld)
  }

  setorder(out, LF_EVT)
  attr(out, "n_dropped") <- n_dropped
  out[]
}


#' Classify each EVT's broad lifeform from the scan canopy structure.
#'
#' HEURISTIC. It only selects SAV / extinction-moisture / heat-content defaults,
#' so a wrong call shifts spread rate rather than invalidating the measured
#' loadings. Add a `lifeform` column to `targets` to override.
#' @export
infer_lifeform <- function(targets) {
  t <- as.data.table(targets)
  if ("lifeform" %in% names(t)) return(t$lifeform)

  cc_pct <- t$cc         # percent
  ht_m   <- t$ch / 10    # metres x 10 -> metres

  fifelse(!is.na(ht_m) & ht_m >= 5 & !is.na(cc_pct) & cc_pct >= 40, "timber",
    fifelse(!is.na(ht_m) & ht_m >= 5, "timber_understory",
      fifelse(!is.na(ht_m) & ht_m >= 0.5, "shrub", "grass")))
}


#' Build one custom fuel model per EVT from the Fuel Tool outputs.
#'
#' Loadings come from the time-lag models (Brown's planar intercept). Depth
#' prefers modeled mean fuel bed depth (MFBD); where missing it falls back to
#' litter height, which is a floor rather than an equivalent -- litter depth
#' understates a fuelbed containing woody material, so those models are flagged
#' in `depth_source`.
#'
#' @param min_depth_cm depth floor. Rothermel divides by fuel bed depth, so a
#'   near-zero depth yields absurd bulk density and spread rates.
#' @export
build_custom_models <- function(targets,
                                fm_defaults   = LCP_FM_DEFAULTS,
                                min_depth_cm  = 1,
                                allow_dynamic = TRUE) {

  t <- copy(as.data.table(targets))

  missing_cols <- setdiff(c("onehr", "tenhr", "hundredhr", "depth"), names(t))
  if (length(missing_cols))
    stop("Custom fuel models need these Fuel Tool outputs: ",
         paste(missing_cols, collapse = ", "),
         ". Populate the surface fuel card, or switch to standard FBFM.")

  t[, has_load := !is.na(onehr) & onehr > 0]
  if (!any(t$has_load))
    stop("No EVT has a usable 1-hour loading. Cannot build custom fuel models.")

  t[, lifeform := infer_lifeform(t)]
  t <- merge(t, fm_defaults, by = "lifeform", all.x = TRUE, sort = FALSE)

  t[, depth_source := fifelse(!is.na(depth) & depth > 0, "MFBD",
                       fifelse(!is.na(litterht) & litterht > 0,
                               "litter height (fallback)", "none"))]
  t[, depth_cm := fifelse(!is.na(depth) & depth > 0, depth, litterht)]
  t[is.na(depth_cm) | depth_cm < min_depth_cm, depth_cm := min_depth_cm]

  t[is.na(liveherb),  liveherb  := 0]
  t[is.na(livewoody), livewoody := 0]
  t[is.na(tenhr),     tenhr     := 0]
  t[is.na(hundredhr), hundredhr := 0]

  t <- t[has_load == TRUE]
  setorder(t, LF_EVT)

  if (nrow(t) > length(LCP_CUSTOM_FM_RANGE))
    stop(nrow(t), " EVTs exceed the ", length(LCP_CUSTOM_FM_RANGE),
         " custom fuel model slots available in the 14-89 range.")

  t[, fm_num  := LCP_CUSTOM_FM_RANGE[seq_len(.N)]]
  t[, fm_code := substr(paste0("E", LF_EVT), 1, 7)]     # <= 7 chars
  t[, fm_type := fifelse(allow_dynamic & liveherb > 0, "dynamic", "static")]
  t[, fm_name := sprintf("IntELiMon EVT %s (%d scan%s, %s)",
                         LF_EVT, n_scans, ifelse(n_scans == 1, "", "s"), depth_source)]

  t[, .(LF_EVT, fm_num, fm_code,
        onehr, tenhr, hundredhr, liveherb, livewoody,
        fm_type, sav_1h, sav_herb, sav_woody,
        depth_cm, xtmoist, heat_dead, heat_live,
        fm_name, lifeform, depth_source, n_scans)]
}


#' Write a FlamMap/FARSITE custom fuel model file.
#'
#' Space-delimited, METRIC header. Column order is fixed by the format:
#'   FMNum FMCode 1H 10H 100H LiveH LiveW FMType 1HSAV LiveHSAV LiveWSAV
#'   Depth XtMoist DHt LHt FMName
#' @export
write_fmd <- function(models, out_fmd) {
  m <- as.data.table(models)
  if (!nrow(m)) stop("No custom fuel models to write.")

  rows <- sprintf(
    "%d %s %.3f %.3f %.3f %.3f %.3f %s %d %d %d %.1f %d %d %d %s",
    m$fm_num, m$fm_code,
    m$onehr, m$tenhr, m$hundredhr, m$liveherb, m$livewoody,
    m$fm_type,
    as.integer(round(m$sav_1h)), as.integer(round(m$sav_herb)),
    as.integer(round(m$sav_woody)),
    m$depth_cm, as.integer(m$xtmoist),
    as.integer(m$heat_dead), as.integer(m$heat_live),
    m$fm_name
  )

  writeLines(c("METRIC", rows), out_fmd)
  out_fmd
}
