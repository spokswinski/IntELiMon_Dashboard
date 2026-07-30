# app/logic/plotting.R
# ---------------------------------------------------------------------------
# Shared time-series card renderer. Used by both the Direct outputs and
# Predictive models tabs, so it lives in the logic layer rather than in a
# single view module. `treatment_dates` is passed in explicitly (it used to
# be read from a global in the single-file app).
#
# NOTE: shiny::validate / shiny::need are called with an explicit shiny::
# prefix. jsonlite also exports validate(); the explicit namespace guarantees
# Shiny's version is used regardless of attach order.
# ---------------------------------------------------------------------------

box::use(
  ggplot2[...],
  app/logic/series[build_metric_series],
  app/logic/constants[DERIVED_METRICS],
)

#' Build a time-series ggplot for one metric column of `data_dt`.
#'
#' @param metric        dropdown key: a column of data_dt or a DERIVED_METRICS key
#' @param y_label       axis / title text
#' @param data_dt       metrics or additional_models_wide table
#' @param treat_dates   character vector of YYYYMMDD treatment dates
#' @param errorbars_on  "on"/"off"
#' @param treatlines_on "on"/"off"
#' @export
metric_series_plot <- function(metric, y_label, data_dt, treat_dates,
                               errorbars_on, treatlines_on) {

  # Resolve derived metrics to their source column + transform
  if (metric %in% names(DERIVED_METRICS)) {
    source_col <- DERIVED_METRICS[[metric]]$source
    transform  <- DERIVED_METRICS[[metric]]$transform
  } else {
    source_col <- metric
    transform  <- identity
  }

  shiny::validate(
    shiny::need(nrow(data_dt) > 0,
                "No data loaded - press Get Data on the Selection Map tab."),
    shiny::need(source_col %in% names(data_dt),
                paste0("Metric '", source_col, "' not found in the data table."))
  )

  smry <- build_metric_series(data_dt, source_col, treat_dates, transform)

  shiny::validate(shiny::need(nrow(smry) > 0,
                              "No valid values for this metric in the loaded scans."))

  p <- ggplot(smry, aes(x = t, y = mean)) +
    geom_line(color = "grey40") +
    geom_point(size = 3)

  if (errorbars_on == "on") {
    p <- p + geom_errorbar(
      aes(ymin = mean - sd, ymax = mean + sd),
      width = 5, na.rm = TRUE
    )
  }

  if (treatlines_on == "on" && length(treat_dates) > 0) {
    tvec <- as.Date(treat_dates, format = "%Y%m%d")
    p <- p + geom_vline(xintercept = tvec, color = "red",
                        linetype = "solid", linewidth = 0.8)
  }

  p +
    scale_x_date(limits = range(smry$t), expand = expansion(mult = 0.05)) +
    labs(x = "Scan date", y = y_label, title = y_label) +
    theme_minimal(base_size = 13)
}
