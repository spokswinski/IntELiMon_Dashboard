# app/view/forestry_tool.R
# ---------------------------------------------------------------------------
# Forestry tool tab. Placeholder module - a template for future development.
# The server takes (id, state) so it can read/write the shared store once
# implemented.
# ---------------------------------------------------------------------------

box::use(
  shiny[...],
)

#' @export
ui <- function(id) {
  ns <- NS(id)
  div(
    style = "padding: 24px; color: #666;",
    h3("Forestry tool"),
    p("This tab is not implemented yet.")
  )
}

#' @export
server <- function(id, state) {
  moduleServer(id, function(input, output, session) {
    # Intentionally empty - build Forestry tool here.
  })
}
