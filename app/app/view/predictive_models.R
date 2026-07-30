# app/view/predictive_models.R
# ---------------------------------------------------------------------------
# Predictive models tab. Four cards (Windows A-D), each plotting the model
# chosen in its dropdown from additional_models_wide. The A-D dropdowns are
# populated here by observing the shared state (in the single-file app this
# was done from the Get Data handler; keeping it in this module avoids a
# cross-namespace updateSelectInput).
# ---------------------------------------------------------------------------

box::use(
  shiny[...],
  bslib[card, card_header, card_body],
  gridlayout[grid_container, grid_card],
  data.table[...],
)
box::use(
  app/logic/plotting[metric_series_plot],
)

#' @export
ui <- function(id) {
  ns <- NS(id)
  grid_container(
    layout = c("IntELiMonDSS modelSpace"),
    row_sizes = c("1fr"),
    col_sizes = c("250px", "1fr"),
    gap_size = "10px",
    grid_card(
      area = "IntELiMonDSS",
      card_header("Select Models"),
      card_body(
        radioButtons(ns("show_treatments_pm"), "Treatment date lines",
                     choices = list("On" = "on", "Off" = "off"),
                     selected = "on", inline = TRUE, width = "100%"),
        radioButtons(ns("show_errorbars_pm"), "Error bars",
                     choices = list("On" = "on", "Off" = "off"),
                     selected = "on", inline = TRUE, width = "100%"),
        selectInput(ns("model_a"), "Window A available models",
                    choices = list("Load data first" = "")),
        selectInput(ns("model_b"), "Window B available models",
                    choices = list("Load data first" = "")),
        selectInput(ns("model_c"), "Window C available models",
                    choices = list("Load data first" = "")),
        selectInput(ns("model_d"), "Window D available models",
                    choices = list("Load data first" = ""))
      )
    ),
    grid_card(
      area = "modelSpace",
      card_body(
        grid_container(
          layout = c(
            "modelA modelB",
            "modelC modelD"
          ),
          row_sizes = c("1fr", "1fr"),
          col_sizes = c("1fr", "1fr"),
          gap_size = "10px",
          grid_card(area = "modelA",
                    card_body(plotOutput(ns("modelA"), height = "100%"))),
          grid_card(area = "modelB",
                    card_body(plotOutput(ns("modelB"), height = "100%"))),
          grid_card(area = "modelC",
                    card_body(plotOutput(ns("modelC"), height = "100%"))),
          grid_card(area = "modelD",
                    card_body(plotOutput(ns("modelD"), height = "100%")))
        )
      )
    )
  )
}

#' @export
server <- function(id, state) {
  moduleServer(id, function(input, output, session) {

    # Populate the Window A-D dropdowns whenever the wide models table
    # changes, staggering defaults so the four cards start on different models.
    observeEvent(state$additional_models_wide(), {
      wide <- state$additional_models_wide()
      model_choices <- setdiff(
        names(wide),
        c("site_name", "plot", "date_code", "scanner_id")
      )
      model_choices <- sort(model_choices)
      if (length(model_choices) == 0) return()

      pick <- function(k) model_choices[min(k, length(model_choices))]
      updateSelectInput(session, "model_a", choices = model_choices, selected = pick(1))
      updateSelectInput(session, "model_b", choices = model_choices, selected = pick(2))
      updateSelectInput(session, "model_c", choices = model_choices, selected = pick(3))
      updateSelectInput(session, "model_d", choices = model_choices, selected = pick(4))
    })

    # One card renderer bound to a dropdown input id
    model_card <- function(input_id) {
      renderPlot({
        key <- input[[input_id]]
        shiny::validate(shiny::need(
          nzchar(key),
          "No models loaded - press Get Data on the Selection Map tab."
        ))
        metric_series_plot(key, key, state$additional_models_wide(),
                           state$treatment_dates(),
                           input$show_errorbars_pm, input$show_treatments_pm)
      })
    }

    output$modelA <- model_card("model_a")
    output$modelB <- model_card("model_b")
    output$modelC <- model_card("model_c")
    output$modelD <- model_card("model_d")
  })
}
