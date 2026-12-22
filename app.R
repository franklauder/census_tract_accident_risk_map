library(shiny)
library(bslib)
library(sf)
library(dplyr)
library(leaflet)
library(htmltools)



map_icar_sf <- readRDS("/Users/francislauder/Documents/census_tract_accident_risk_map/data/map_icar_app.rds")

extreme_tract_count_combined <- readRDS("/Users/francislauder/Documents/census_tract_accident_risk_map/data/extreme_tract_count_combined.rds")




state_bbox <- as.numeric(st_bbox(map_icar_sf))
max_val <- max(abs(log(map_icar_sf$spatial_RR)), na.rm = TRUE)
rr_min <- floor(min(map_icar_sf$spatial_RR, na.rm = TRUE) * 10) / 10
rr_max <- ceiling(max(map_icar_sf$spatial_RR, na.rm = TRUE) * 10) /10


pal_car <- colorNumeric(
  palette = "RdYlBu",
  domain = c(-max_val, max_val),
  reverse = TRUE
)

make_labels <- function(df) {
  sprintf(
    "<strong>Tract GEOID:</strong> %s<br/> 
     <strong>Spatial Rate Multiplier:</strong> %.2fx<br/>
     <strong>95%% CrI:</strong> [%.2fx, %.2fx]",
    df$GEOID,
    df$spatial_RR,
    df$spatial_RR_lower,
    df$spatial_RR_upper
  ) |> lapply(HTML)
}

ui <- page_sidebar(
  title = "Massacusetts Census Tract Acccident Risk",
  theme = bs_theme(bootswatch = "flatly"),
  fillable = TRUE,

  sidebar = sidebar(
    width = 300,
    sliderInput(
      inputId = "rr_range",
      label = "Filter Spatial Rate Multiplier (RR):",
      min = rr_min,
      max = rr_max,
      value = c(rr_min, rr_max),
      step = 0.1,
      post = "x"
    ),
    selectizeInput(
      inputId = "selected_geoid",
      label = "Zoom to Census Tract (GEOID):",
      choices = c("All Tracts" = "", sort(unique(map_icar_sf$GEOID))),
      selected = "",
      options = list(placeholder = "Type or select a GEOID...")
    ),
    actionButton(
      inputId = "reset_view",
      label = "Reset Map & Filters",
      class = "btn-outline-secondary w-100 mt-2"
    ),
    hr(),
    uiOutput("tract_summary"),
    helpText(
      "Values > 1.0x (red) indicate higher accident risk then the statewide baseline ",
      "after adjusting for population, day type, month, and neighbor splillover.",

      "Markers represent accidents within significantly higher or lower risk census tracts.",
      "Clicking on a marker provides information on individual accident."
    )
  ),
  card(
    full_screen = TRUE,
    card_body(
      padding = 0,
      leafletOutput("icar_map", height = "100%")
    )
  )
)


server <- function(input, output, session) {
  
  filtered_tracts <- reactive({
    map_icar_sf |> 
      filter(
        spatial_RR >= input$rr_range[1],
        spatial_RR <= input$rr_range[2]
      )
  })


  output$icar_map <- renderLeaflet({
    leaflet(map_icar_sf, options = leafletOptions(minZoom = 9.4, maxZoom = 18)) |> 
      addProviderTiles(providers$Esri.WorldGrayCanvas, group = "Light Basemap") |> 
      addProviderTiles(providers$Esri.WorldStreetMap, group = "Street Map") |> 
      setView(lng = -071.9402820, lat = 42.3116934, zoom = 12) |> 
      fitBounds(state_bbox[1], state_bbox[2], state_bbox[3], state_bbox[4]) |> 
      addPolygons(
        layerId = ~GEOID,
        fillColor = ~pal_car(log(spatial_RR)),
        weight = 0.5,
        opacity = 1,
        color = "white",
        fillOpacity = 0.75,
        highlightOptions = highlightOptions(
          weight = 2,
          color = "#222222",
          fillOpacity = 0.9,
          bringToFront = TRUE

        ),
        label = make_labels(map_icar_sf),
        labelOptions = labelOptions(
          style = list("font-weight" = "normal", padding = "4px 8px"),
          textsize = "13px",
          direction = "auto"
        )
      ) |> 
      addLayersControl(
        baseGroups = c("Light Basemap", "Street Map"),
        options = layersControlOptions(collapsed = TRUE)
      )  |> 
      addMarkers(
    data = extreme_tract_count_combined,
    lng = ~LONGITUDE,
    lat = ~LATITUDE,
    popup = ~paste("Accident ID: ", ID,
                   "<br>City: ", City,
                   "<br>Road Type: ", road_category,
                   "<br>Road: ", Street,
                   "<br>Accident Extreme Effect: ", accident_extreme_effect)
  ) |> 
      addLegend(
        pal = pal_car,
        values = c(-max_val, max_val),
        opacity = 0.75,
        title = "Log Spatial Rate Ratio<br>(0 = Statewide Avg)",
        position = "bottomright"
      )  
  })

  # Update polygons dynamically when slider changes
  observeEvent(filtered_tracts(),{
    df <- filtered_tracts()
    proxy <- leafletProxy("icar_map") |> 
      clearShapes()

    if (nrow(df) > 0) {
      proxy |> 
        addPolygons(
          data = df,
          layerId = ~GEOID,
          fillColor = ~pal_car(log(spatial_RR)),
          weight = 0.5,
          opacity = 1,
          color = "white",
          fillOpacity = 0.75,
          highlightOptions = highlightOptions(
            weight = 2,
            color = "#222222",
            fillOpacity = 0.9,
            bringToFront = TRUE
          ),
          label = make_labels(df),
          labelOptions = labelOptions(
            style = list("font-weight" = "normal", padding = "4px 8px"),
            textsize = "13px",
            direction = "auto"
          )
        )
    }
  }, ignoreInit = TRUE)

  # Zoom to a specific GEOID when chosen from dropdown
  observeEvent(input$selected_geoid, {
    req(input$selected_geoid != "")
    target <- map_icar_sf |> filter(GEOID == input$selected_geoid)
    if (nrow(target) == 1) {
      bbox <- as.numeric(st_bbox(target))
      leafletProxy("icar_map") |> 
        fitBounds(bbox[1], bbox[2], bbox[3], bbox[4], options = list(maxZoom = 13))
    }
  })

  # Reset button handler
  observeEvent(input$reset_view, {
    updateSliderInput(session, "rr_range", value = c(rr_min, rr_max))
    updateSelectizeInput(session, "selected_geoid", selected = "")
    leafletProxy("icar_map") |> 
      fitBounds(state_bbox[1], state_bbox[2], state_bbox[3], state_bbox[4])
  })

  # Live tract count summary in sidebar
  output$tract_summary <- renderUI({
    n_shown <- nrow(filtered_tracts())
    n_total <- nrow(map_icar_sf)
    tags$p(
      tags$strong("Displayed Tracts: "),
      sprintf("%s of %s (%.1f%%)", format(n_shown, big.mark = ","), format(n_total, big.mark = ","), (n_shown / n_total) *100)
    )
  })
  }
  
  shinyApp(ui, server)