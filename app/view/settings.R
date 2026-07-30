# app/view/settings.R
#
# Navbar settings. Currently just the LFPS email, which LANDFIRE has required on
# every Product Service request since the LFPSv2 update. Held in app state so
# any tab making an LFPS call can read it, rather than each tab carrying its own
# copy of the field.
#
# The email is used only in the outgoing LFPS request. It is not stored server
# side by this app beyond the session, and rlandfire does not persist it either.
# Set LFPS_EMAIL in .Renviron to pre-fill it for a deployed instance.

box::use(
  shiny[
    NS, actionLink, div, h5, icon, modalButton, modalDialog, moduleServer,
    observeEvent, p, reactive, removeModal, showModal, span, tagList, tags,
    textInput, req
  ],
)

#' @export
ui <- function(id) {
  ns <- NS(id)
  tagList(
    actionLink(ns("open"), label = "Settings", icon = icon("gear")),
    span(id = ns("email_badge"), class = "navbar-text ms-2")
  )
}

#' @param state app state store; this module writes state$lfps_email.
#' @export
server <- function(id, state) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    observeEvent(input$open, {
      showModal(modalDialog(
        title = "Settings",
        h5("LANDFIRE Product Service"),
        p("LFPS requires an email address with every request. It is sent only ",
          "to LANDFIRE as part of the data request."),
        textInput(ns("email"), "LFPS email",
                  value = state$lfps_email %||% "",
                  placeholder = "you@usgs.gov", width = "100%"),
        p(tags$small("Set LFPS_EMAIL in .Renviron to pre-fill this for all users ",
                     "of a deployed instance.")),
        footer = tagList(modalButton("Cancel"),
                         shiny::actionButton(ns("save"), "Save", class = "btn-primary")),
        easyClose = TRUE
      ))
    })

    observeEvent(input$save, {
      email <- trimws(input$email %||% "")
      if (nzchar(email) && !grepl("@", email, fixed = TRUE)) {
        showModal(modalDialog(
          title = "Invalid email",
          "That does not look like an email address. LFPS will reject the request.",
          easyClose = TRUE, footer = modalButton("OK")
        ))
        return()
      }
      state$lfps_email <- email
      removeModal()
    })

    reactive(state$lfps_email)
  })
}

`%||%` <- function(a, b) if (is.null(a)) b else a
