# app/main.R
# ---------------------------------------------------------------------------
# Application entrypoint (called by rhino::app()). Assembles the page_navbar,
# creates the shared reactive state store once per session, and wires each tab
# module to it. To add a tab: create app/view/<name>.R exporting ui()/server(),
# import it below, add a nav_panel to `ui`, and call its server in `server`.
# ---------------------------------------------------------------------------

box::use(
  shiny[NS, moduleServer, tags, includeCSS],
  bslib[page_navbar, nav_panel, bs_theme],
)
box::use(
  app/logic/app_state[new_app_state],
  app/view/selection_map,
  app/view/direct_outputs,
  app/view/predictive_models,
  app/view/fuel_tool,
  app/view/forestry_tool,
  app/view/rothrmel,
  app/view/help,
)

#' @export
ui <- function(id) {
  ns <- NS(id)
  page_navbar(
    title       = "IntELiMon Dashboard",
    selected    = "Selection Map",
    collapsible = TRUE,
    theme       = bs_theme(),
    # Styles are attached here rather than via app/styles/main.scss: page_navbar
    # builds a complete page and Rhino's separate stylesheet link does not
    # reliably merge into it, so the header slot is the dependable place.
    header      = tags$head(includeCSS("app/static/styles.css")),
    nav_panel("Selection Map",    selection_map$ui(ns("selection_map"))),
    nav_panel("Direct outputs",   direct_outputs$ui(ns("direct_outputs"))),
    nav_panel("Predictive models", predictive_models$ui(ns("predictive_models"))),
    nav_panel("Fuel tool",        fuel_tool$ui(ns("fuel_tool"))),
    nav_panel("Forestry tool",    forestry_tool$ui(ns("forestry_tool"))),
    nav_panel("rothRmel",         rothrmel$ui(ns("rothrmel"))),
    nav_panel("Help",             help$ui(ns("help")))
  )
}

#' @export
server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # One shared state store for the whole session
    state <- new_app_state()

    selection_map$server("selection_map", state)
    direct_outputs$server("direct_outputs", state)
    predictive_models$server("predictive_models", state)
    fuel_tool$server("fuel_tool", state)
    forestry_tool$server("forestry_tool", state)
    rothrmel$server("rothrmel", state)
    help$server("help", state)
  })
}
