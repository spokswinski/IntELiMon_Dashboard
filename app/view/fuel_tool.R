# app/view/fuel_tool.R
# ---------------------------------------------------------------------------
# Fuel tool tab. Surface / canopy / time-lag fuel cards prefilled from the
# loaded scans, plus an AOI draw map. Reads metrics + additional_models_wide
# from shared state and writes the drawn polygon to state$aoi_polygon.
# Dynamic input ids built inside renderUI are namespaced with session$ns.
# ---------------------------------------------------------------------------

box::use(
  shiny[...],
  bslib[card, card_header, card_body],
  gridlayout[grid_container, grid_card],
  data.table[...],
  leaflet[...],
  leaflet.extras[...],
  stats[setNames],
)
box::use(
  app/logic/fuel[
    SURFACE_FUEL_MODELS, COVER_CLASS_MODELS, TIMELAG_FUEL_MODELS,
    CANOPY_FUEL_ROWS, BROWN_CLASSES, brown_class_load
  ],
)

#' @export
ui <- function(id) {
  ns <- NS(id)
  grid_container(
    layout = c("IntELiMonDSS fuelSpace"),
    row_sizes = c("1fr"),
    col_sizes = c("250px", "1fr"),
    gap_size = "10px",
    grid_card(
      area = "IntELiMonDSS",
      card_header("Fuel data source"),
      card_body(
        radioButtons(ns("fuel_source"), label = NULL,
          choices = list("Modeled/User defined" = "modeled",
                         "LANDFIRE derived"      = "landfire"),
          selected = "modeled", width = "100%"),
        radioButtons(ns("fuel_agg"), "Plot aggregation",
          choices = list("Most recent per plot" = "recent",
                         "Mean of all scans"    = "all"),
          selected = "recent", width = "100%"),
        selectInput(ns("cover_class"), "Surface fuel cover class",
          choices = setNames(
            names(COVER_CLASS_MODELS),
            vapply(COVER_CLASS_MODELS, `[[`, character(1), "label")
          ))
      )
    ),
    grid_card(
      area = "fuelSpace",
      card_body(
        grid_container(
          layout = c(
            "surfaceFuel canopyFuel",
            "timelagFuel emptyCard "
          ),
          row_sizes = c("1fr", "1fr"),
          col_sizes = c("1fr", "1fr"),
          gap_size = "10px",
          grid_card(area = "surfaceFuel", class = "fuel-card",
                    card_header("Surface fuel models"),
                    card_body(uiOutput(ns("surface_fuel_ui")))),
          grid_card(area = "canopyFuel", class = "fuel-card",
                    card_header("Canopy fuels"),
                    card_body(uiOutput(ns("canopy_fuel_ui")))),
          grid_card(area = "timelagFuel", class = "fuel-card",
                    card_header("Time lag fuels"),
                    card_body(uiOutput(ns("timelag_fuel_ui")))),
          grid_card(area = "emptyCard", class = "fuel-card",
            card_body(
              div(style = "display:flex; height:100%; gap:10px;",
                div(style = "flex:1; min-width:0;",
                    leafletOutput(ns("aoi_map"), height = "100%")),
                div(style = "width:150px; flex:none; display:flex;
                             flex-direction:column; gap:6px;",
                    actionButton(ns("btn_fuel_dud1"), "Download LCP", width = "100%"),
                    actionButton(ns("btn_fuel_dud2"), "Download FastFuels", width = "100%"),
                    actionButton(ns("btn_fuel_dud3"), "Download fuel report", width = "100%"),
                    actionButton(ns("btn_fuel_dud4"), "Download FCCS", width = "100%")
                )
              )
            )
          )
        )
      )
    )
  )
}

#' @export
server <- function(id, state) {
  moduleServer(id, function(input, output, session) {

    # Aggregate a source table to one row per column, honoring the plot-
    # aggregation radio (most recent scan per site/plot, or all scans).
    aggregate_scans <- function(src) {
      if (nrow(src) == 0) return(data.table())
      m <- as.data.table(copy(src))
      if (input$fuel_agg == "recent") {
        m[, .d := as.Date(date_code, format = "%Y%m%d")]
        setorder(m, site_name, plot, -.d)
        m <- m[, .SD[1], by = .(site_name, plot)]
        m[, .d := NULL]
      }
      m
    }

    fuel_scans  <- reactive({ aggregate_scans(state$metrics()) })
    fuel_models <- reactive({ aggregate_scans(state$additional_models_wide()) })

    # Mean of a column, looked up in whichever table holds it. Direct scan
    # metrics (CBH, canopyCover, LF_*) live in `metrics`; the fuel/cover/time-
    # lag MODELS (MFBDmod, onehrmod, Grassmod, ...) live in the wide models
    # table. Falls back across both so column placement doesn't matter.
    fuel_mean <- function(col) {
      for (m in list(fuel_scans(), fuel_models())) {
        if (nrow(m) > 0 && col %in% names(m)) {
          v <- suppressWarnings(as.numeric(m[[col]]))
          if (!all(is.na(v))) return(mean(v, na.rm = TRUE))
        }
      }
      NA_real_
    }

    # One label + editable numeric box row (dynamic id -> namespaced).
    fuel_input_row <- function(id_suffix, label, value) {
      ns  <- session$ns
      val <- if (is.na(value)) NA else round(value, 3)
      div(class = "fuel-row",
          tags$span(label, class = "fuel-label"),
          div(style = "width:76px; flex:none;",
              tags$div(class = "compact-num",
                       numericInput(ns(id_suffix), label = NULL, value = val)))
      )
    }

    # ---- Surface fuel models card ----
    output$surface_fuel_ui <- renderUI({
      landfire <- input$fuel_source == "landfire"

      cover_key <- input$cover_class
      cover_lab <- if (!is.null(cover_key) && nzchar(cover_key))
        COVER_CLASS_MODELS[[cover_key]]$label else "Fine fuels cover %"
      cover_val <- if (landfire || is.null(cover_key) || !nzchar(cover_key)) NA
        else fuel_mean(COVER_CLASS_MODELS[[cover_key]]$col)

      rows <- list(fuel_input_row("sf_cover", cover_lab, cover_val))

      for (k in names(SURFACE_FUEL_MODELS)) {
        m   <- SURFACE_FUEL_MODELS[[k]]
        val <- if (landfire) NA else fuel_mean(m$col)
        rows <- c(rows, list(fuel_input_row(paste0("sf_", k), m$label, val)))
      }
      tagList(rows)
    })

    # ---- Time lag fuels card (counts -> Brown tons/acre) ----
    output$timelag_fuel_ui <- renderUI({
      ns <- session$ns
      landfire <- input$fuel_source == "landfire"

      rows <- lapply(names(TIMELAG_FUEL_MODELS), function(k) {
        m   <- TIMELAG_FUEL_MODELS[[k]]
        val <- if (landfire) NA else fuel_mean(m$col)
        cnt <- if (is.na(val)) NA else round(val)   # whole intercepts
        div(class = "fuel-row",
            tags$span(m$label, class = "fuel-label"),
            div(style = "width:58px; flex:none;",
                tags$div(class = "compact-num",
                         numericInput(ns(paste0("tl_", k)), label = NULL, value = cnt))),
            div(style = "width:58px; flex:none; text-align:right; font-size:12px;",
                textOutput(ns(paste0("tl_out_", k)), inline = TRUE))
        )
      })

      tagList(div(class = "timelag-card",
        div(class = "fuel-row", style = "font-weight:bold;",
            tags$span("", class = "fuel-label"),
            tags$span("Count", style = "width:58px; font-size:11px;"),
            tags$span("Tons/acre", style = "width:58px; text-align:right; font-size:11px;")),
        rows,
        hr(style = "margin:2px 0;"),
        div(class = "fuel-row", style = "font-weight:bold;",
            tags$span("Total", class = "fuel-label"),
            tags$span("", style = "width:58px;"),
            div(style = "width:58px; text-align:right; font-size:12px;",
                textOutput(ns("tl_out_total"), inline = TRUE)))
      ))
    })

    # Per-class tons/acre outputs (gray boxes) + total
    local({
      for (k in names(TIMELAG_FUEL_MODELS)) {
        local({
          key <- k
          output[[paste0("tl_out_", key)]] <- renderText({
            load <- brown_class_load(input[[paste0("tl_", key)]],
                                     BROWN_CLASSES[[key]])
            if (is.na(load)) "-" else sprintf("%.3f", load)
          })
        })
      }
    })

    output$tl_out_total <- renderText({
      total <- sum(vapply(names(TIMELAG_FUEL_MODELS), function(k) {
        load <- brown_class_load(input[[paste0("tl_", k)]], BROWN_CLASSES[[k]])
        if (is.na(load)) 0 else load
      }, numeric(1)))
      sprintf("%.3f", total)
    })

    # ---- Canopy fuels card ----
    output$canopy_fuel_ui <- renderUI({
      landfire <- input$fuel_source == "landfire"

      rows <- lapply(names(CANOPY_FUEL_ROWS), function(k) {
        r <- CANOPY_FUEL_ROWS[[k]]
        # In LANDFIRE mode, CBD comes from LF_CBD; other canopy rows have no
        # LANDFIRE equivalent -> blank/editable.
        val <- if (landfire && r$col != "LF_CBD") NA else fuel_mean(r$col)
        # canopyCover is a 0-1 ratio -> show as percent
        if (r$col == "canopyCover" && !is.na(val)) val <- val * 100
        fuel_input_row(paste0("cf_", k), r$label, val)
      })
      tagList(rows)
    })

    # ---- AOI draw map ----
    output$aoi_map <- renderLeaflet({
      leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
        addProviderTiles(providers$Esri.WorldImagery) |>
        fitBounds(-125, 24, -66, 50) |>          # CONUS default
        addDrawToolbar(
          targetGroup       = "aoi",
          polygonOptions    = drawPolygonOptions(),
          rectangleOptions  = drawRectangleOptions(),
          polylineOptions   = FALSE,
          circleOptions     = FALSE,
          markerOptions     = FALSE,
          circleMarkerOptions = FALSE,
          editOptions = editToolbarOptions(edit = TRUE, remove = TRUE)
        )
    })

    # Center the AOI map on the selected plots when metrics load
    observeEvent(state$metrics(), {
      m <- fuel_scans()
      if (nrow(m) == 0) return()
      coords <- as.data.table(state$plots)[
        paste(site_name, plot) %in% unique(paste(m$site_name, m$plot)),
        .(Longitude, Latitude)
      ]
      if (nrow(coords) == 0) return()
      leafletProxy("aoi_map", session) |>
        fitBounds(min(coords$Longitude), min(coords$Latitude),
                  max(coords$Longitude), max(coords$Latitude))
    })

    # Capture drawn/edited features and store as an sf polygon in state.
    store_aoi_feature <- function(feat) {
      if (is.null(feat)) { state$aoi_polygon(NULL); return(invisible()) }

      coords <- feat$geometry$coordinates[[1]]
      ring   <- do.call(rbind, lapply(coords, function(p) c(p[[1]], p[[2]])))
      if (!identical(ring[1, ], ring[nrow(ring), ])) ring <- rbind(ring, ring[1, ])

      poly <- sf::st_sf(
        geometry = sf::st_sfc(sf::st_polygon(list(ring)), crs = 4326)
      )
      state$aoi_polygon(poly)

      area_ha <- as.numeric(sf::st_area(sf::st_transform(poly, 5070))) / 1e4
      showNotification(
        sprintf("AOI stored (%d vertices, %.1f ha).", nrow(ring) - 1, area_ha),
        type = "message", duration = 4
      )
    }

    observeEvent(input$aoi_map_draw_new_feature, {
      store_aoi_feature(input$aoi_map_draw_new_feature)
    })
    observeEvent(input$aoi_map_draw_edited_features, {
      f <- input$aoi_map_draw_edited_features
      if (!is.null(f$features) && length(f$features) > 0) {
        store_aoi_feature(f$features[[length(f$features)]])
      }
    })
    observeEvent(input$aoi_map_draw_deleted_features, {
      state$aoi_polygon(NULL)
      showNotification("AOI cleared.", type = "message", duration = 3)
    })
  })
}
