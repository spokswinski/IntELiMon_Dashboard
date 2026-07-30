# app/logic/state.R
#
# Shared reactive state, replacing the `<<-` globals from dashboard_app.R.
#
# This is the "idiomatic" end of the state-management decision you had pending:
# one reactiveValues store created once in main.R and passed down to each view
# module. Modules read from it and write to it, but they never reach into the
# global environment. Anything a second tab needs to see lives here; anything
# only one tab cares about stays in that module's own reactiveValues.

box::use(
  shiny[reactiveValues],
)

#' @export
new_app_state <- function() {
  reactiveValues(
    # --- credentials / settings ---------------------------------------------
    lfps_email = Sys.getenv("LFPS_EMAIL", ""),   # seeded from env if present

    # --- scan selection and retrieval ---------------------------------------
    scan_calls          = NULL,   # site_name, plot, date_code, scan_name, scanner_id
    metrics             = NULL,
    tree_inventory      = NULL,
    additional_models   = NULL,
    additional_models_wide = NULL,

    # --- fuel tool ------------------------------------------------------------
    fuel_source   = "modeled",    # "modeled" | "user" | "landfire"
    fuel_modeled  = NULL,
    fuel_user     = NULL,
    fuel_landfire = NULL
  )
}

#' Resolve the currently-selected fuel table.
#' Keeps the modeled/user/landfire switch in one place so the LCP tab (and
#' anything else downstream) doesn't have to re-implement it.
#' @export
active_fuels <- function(state) {
  switch(state$fuel_source %||% "modeled",
    modeled  = state$fuel_modeled,
    user     = state$fuel_user,
    landfire = state$fuel_landfire,
    state$fuel_modeled
  )
}

`%||%` <- function(a, b) if (is.null(a)) b else a
