# app/view/lcp_tool.R
#
# LCP Builder card for the Fuel Tool tab.
#
# Reads: state$metrics, state$lfps_email, and the active fuel table.
# Writes: nothing to app state -- outputs are files, held in module-local rv.
#
# NOTE on validation: shiny::validate() only does anything inside a render*()
# context. Inside observeEvent() it fails silently, which is exactly where the
# Build button lives. So logic modules stop() and the observer wraps them in
# try() + showModal(). validate(need(...)) is still used in the render outputs
# below, with the explicit prefix (jsonlite::validate masking).

box::use(
  shiny[
    NS, actionButton, column, downloadButton, downloadHandler, fluidRow,
    helpText, hr, moduleServer, need, observe, observeEvent, p, pre,
    radioButtons, reactive, reactiveValues, renderText, renderTable,
    selectInput, setProgress, showModal, modalDialog, modalButton, tabPanel,
    tabsetPanel, tableOutput, tags, validate, verbatimTextOutput, withProgress
  ],
  bslib[card, card_body, card_header],
  leaflet[
    addCircleMarkers, addLayersControl, addProviderTiles, clearGroup, leaflet,
    leafletOutput, leafletProxy, providers, renderLeaflet
  ],
  leaflet.extras[
    addDrawToolbar, drawPolygonOptions, drawRectangleOptions, editToolbarOptions
  ],
  data.table[copy, fwrite, ":="],
  utils[zip],
  app/logic/lcp_constants[LCP_LOAD_CONV, LCP_DEPTH_CONV],
  app/logic/lcp_fuels[build_custom_models, evt_targets, write_fmd],
  app/logic/lcp_landfire[
    aoi_acres, aoi_from_feature, assign_custom_models, check_band_order,
    evt_codes_present, fetch_landfire, normalize_by_evt
  ],
  app/logic/lcp_write[write_lcp],
)

#' @export
ui <- function(id) {
  ns <- NS(id)

  card(
    card_header("LCP Builder"),
    card_body(
      leafletOutput(ns("aoi_map"), height = 300),
      helpText(
        "Draw a rectangle to define the AOI. Canopy fuels are normalized to the ",
        "loaded scans at the EVT level, and one custom fuel model is generated ",
        "per EVT from the surface fuel loadings."
      ),
      fluidRow(
        column(4, radioButtons(ns("fuel_mode"), "Surface fuel",
          choices = c("Custom models from loadings" = "custom",
                      "Keep LANDFIRE FBFM"          = "standard"))),
        column(4, radioButtons(ns("mode"), "Canopy normalization",
          choices = c("Scale within EVT"   = "ratio",
                      "Replace within EVT" = "replace"))),
        column(4, radioButtons(ns("agg"), "Aggregate scans by",
          choices = c("Mean" = "mean", "Median" = "median")))
      ),
      fluidRow(
        column(4, selectInput(ns("fbfm"), "Base fuel model set",
          choices = c("FBFM40" = "240FBFM40", "FBFM13" = "240FBFM13"))),
        column(4, selectInput(ns("load_units"), "Loading units",
          choices = names(LCP_LOAD_CONV), selected = "tons/acre")),
        column(4, selectInput(ns("depth_units"), "Depth units",
          choices = names(LCP_DEPTH_CONV), selected = "m"))
      ),
      actionButton(ns("build"), "Build LCP", class = "btn-primary"),
      downloadButton(ns("download"), "Download LCP"),
      hr(),
      verbatimTextOutput(ns("status")),
      tabsetPanel(
        tabPanel("Normalization",      tableOutput(ns("report"))),
        tabPanel("Custom fuel models", tableOutput(ns("fmd_table")))
      )
    )
  )
}

#' @param state app state store (provides metrics and lfps_email).
#' @param active_fuels reactive returning the currently-selected fuel table,
#'   one row per scan. Single wiring point to the other Fuel Tool cards.
#' @param plot_locations optional reactive of plot coordinates for map context.
#' @export
server <- function(id, state, active_fuels, plot_locations = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {

    rv <- reactiveValues(
      aoi = NULL, files = NULL, report = NULL, models = NULL,
      status = "Draw an AOI to begin."
    )

    alert <- function(title, ...) {
      showModal(modalDialog(title = title, ..., easyClose = TRUE,
                            footer = modalButton("OK")))
    }

    output$aoi_map <- renderLeaflet({
      leaflet() |>
        addProviderTiles(providers$CartoDB.Positron, group = "Political") |>
        addProviderTiles(providers$Esri.WorldImagery, group = "Imagery") |>
        addLayersControl(baseGroups = c("Political", "Imagery")) |>
        addDrawToolbar(
          polylineOptions  = FALSE, circleOptions = FALSE,
          markerOptions    = FALSE, circleMarkerOptions = FALSE,
          rectangleOptions = drawRectangleOptions(),
          polygonOptions   = drawPolygonOptions(),
          singleFeature    = TRUE,
          editOptions      = editToolbarOptions()
        )
    })

    observe({
      pl <- plot_locations()
      if (is.null(pl) || !nrow(pl)) return()
      leafletProxy("aoi_map") |>
        clearGroup("plots") |>
        addCircleMarkers(data = pl, group = "plots", radius = 4,
                         stroke = FALSE, fillOpacity = 0.8)
    })

    # --- AOI state. Tracked explicitly so deletion actually clears it; relying
    # --- on input$..._draw_new_feature alone leaves a stale AOI behind.
    observeEvent(input$aoi_map_draw_new_feature, {
      rv$aoi    <- aoi_from_feature(input$aoi_map_draw_new_feature)
      acres     <- aoi_acres(rv$aoi)
      rv$status <- sprintf("AOI selected: %s acres.", format(round(acres), big.mark = ","))
      if (acres > 1e6)
        alert("Large AOI",
              sprintf("This AOI is about %s acres. LFPS will likely reject a request this size.",
                      format(round(acres), big.mark = ",")))
    })

    observeEvent(input$aoi_map_draw_edited_features, {
      f <- input$aoi_map_draw_edited_features$features
      if (length(f)) rv$aoi <- aoi_from_feature(f[[1]])
    })

    observeEvent(input$aoi_map_draw_deleted_features, {
      rv$aoi    <- NULL
      rv$status <- "AOI cleared. Draw a new one to continue."
    })

    # --- Build ---------------------------------------------------------------
    observeEvent(input$build, {

      if (is.null(rv$aoi)) {
        alert("No area of interest",
              p("Draw a rectangle or polygon on the map to define the AOI, then ",
                "click Build LCP again."),
              p(tags$small("Use the rectangle tool at the top-left of the map.")))
        return()
      }

      email <- state$lfps_email %||% ""
      if (!nzchar(email) || !grepl("@", email, fixed = TRUE)) {
        alert("LFPS email required",
              p("The LANDFIRE Product Service requires an email address with ",
                "every request."),
              p("Open ", tags$b("Settings"), " in the navbar and add one."))
        return()
      }

      fuels <- active_fuels()
      if (is.null(fuels) || !nrow(fuels)) {
        alert("No fuel data",
              "No scans are loaded. Run Get Data and populate the fuel cards ",
              "before building an LCP.")
        return()
      }

      res <- try(withProgress(message = "Building LCP", value = 0, {

        setProgress(0.10, detail = "Deriving EVT targets from scans")
        targets <- evt_targets(fuels, metrics_dt = state$metrics, agg = input$agg,
                               load_units = input$load_units,
                               depth_units = input$depth_units)

        models <- NULL
        if (input$fuel_mode == "custom") {
          setProgress(0.18, detail = "Building custom fuel models")
          models <- build_custom_models(targets)
        }

        setProgress(0.28, detail = "Requesting layers from LANDFIRE (LFPS)")
        lf <- fetch_landfire(rv$aoi, email = email, fbfm = input$fbfm)
        band_warnings <- check_band_order(lf)

        setProgress(0.65, detail = "Normalizing canopy fuels by EVT")
        norm <- normalize_by_evt(lf, targets, mode = input$mode)
        lf   <- norm$raster
        rpt  <- norm$report

        files <- character(0)
        if (!is.null(models)) {
          setProgress(0.78, detail = "Assigning custom fuel models")
          lf  <- assign_custom_models(lf, models)
          fmd <- file.path(tempdir(),
                           sprintf("intelimon_%s.fmd", format(Sys.Date(), "%Y%m%d")))
          files <- c(files, fmd = write_fmd(models, fmd))
        }

        unmatched <- setdiff(evt_codes_present(lf), targets$LF_EVT)

        setProgress(0.90, detail = "Writing landscape file")
        out_lcp <- file.path(tempdir(),
                             sprintf("intelimon_%s.lcp", format(Sys.Date(), "%Y%m%d")))
        files <- c(write_lcp(
          lf, out_lcp,
          description = sprintf("IntELiMon EVT-normalized, %d scans, %d EVTs",
                                sum(targets$n_scans), nrow(targets)),
          has_custom_models = !is.null(models)), files)

        rpt_csv <- file.path(tempdir(), "normalization_report.csv")
        fwrite(merge(targets, rpt, by = "LF_EVT", all = TRUE), rpt_csv)
        files <- c(files, report = rpt_csv)

        list(files = files, report = rpt, models = models, targets = targets,
             unmatched = unmatched, warnings = band_warnings)
      }), silent = TRUE)

      if (inherits(res, "try-error")) {
        alert("Could not build the LCP", pre(conditionMessage(attr(res, "condition"))))
        return()
      }

      rv$files  <- res$files
      rv$report <- res$report
      rv$models <- res$models

      fallback_n <- if (!is.null(res$models))
        sum(res$models$depth_source == "litter height (fallback)") else 0L

      rv$status <- paste0(
        sprintf("LCP built. %d EVT(s) normalized from %d scan(s).",
                nrow(res$targets), sum(res$targets$n_scans)),
        if (!is.null(res$models))
          sprintf("\n%d custom fuel model(s) written to .fmd (numbers %d-%d).",
                  nrow(res$models), min(res$models$fm_num), max(res$models$fm_num)) else "",
        if (fallback_n > 0)
          sprintf("\n%d model(s) used litter height in place of MFBD -- review the depth column.",
                  fallback_n) else "",
        if (length(res$unmatched))
          sprintf("\n%d EVT(s) in the AOI had no matching scan and kept native LANDFIRE values: %s",
                  length(res$unmatched), paste(res$unmatched, collapse = ", ")) else "",
        if (length(res$warnings))
          paste0("\nWarnings:\n", paste(res$warnings, collapse = "\n")) else ""
      )
    })

    output$status <- renderText(rv$status)

    output$report <- renderTable({
      validate(need(!is.null(rv$report), "Build an LCP to see the report."))
      copy(rv$report)[, .(EVT = LF_EVT, Band = band,
                          `LANDFIRE mean` = round(lf_mean, 1),
                          `Scan target`   = round(target, 1),
                          Factor          = round(factor, 3))]
    })

    output$fmd_table <- renderTable({
      validate(need(!is.null(rv$models), "No custom fuel models built."))
      copy(rv$models)[, .(EVT = LF_EVT, `FM #` = fm_num, Code = fm_code,
                          Lifeform = lifeform,
                          `1h` = round(onehr, 2), `10h` = round(tenhr, 2),
                          `100h` = round(hundredhr, 2),
                          `Depth (cm)` = round(depth_cm, 1),
                          `Depth from` = depth_source, Type = fm_type)]
    })

    output$download <- downloadHandler(
      filename = function() sprintf("intelimon_lcp_%s.zip", format(Sys.Date(), "%Y%m%d")),
      content  = function(file) {
        if (is.null(rv$files)) {
          alert("Nothing to download", "Build the LCP before downloading.")
          stop("No LCP built yet.")
        }
        old <- setwd(dirname(rv$files[["lcp"]])); on.exit(setwd(old), add = TRUE)
        zip(file, basename(unname(rv$files)), flags = "-j9X")
      }
    )
  })
}

`%||%` <- function(a, b) if (is.null(a)) b else a
