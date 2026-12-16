library(shiny)
library(bslib)
library(sf)
library(dplyr)
library(leaflet)
library(htmltools)

map_icar_sf <- readRDS("data/map_icar_app")

state_bbox <- as.numeric(state_bbox(map_icar_sf))
max_val <- max(abs(log(map_icar_sf$spatial_RR)), na.rm = TRUE)
rr_min <- floor(min(map_icar_sf$spatial_RR, na.rm = TRUE) * 10) / 10
rr_min <- ceiling(max(map_icar_sf$spatial_RR, na.rm = TRUE) * 10) /10


pal_car <- colorNumeric(
  palette = "RdYlBu",
  domain = c(-max_val, max_val),
  reverse = TRUE
)

make_labels <- function(df) {
  sprintf(
    "<strong>Tract GEOID:</strong> %s<br/> 
     <strong>Spatial Rate Multiplier:</strong> %.2fx<br/>
     <strong>95% CrI: </strong> [%.2fx, %.2fx",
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
      "after adjusting for population, day type, month, and neighbor splillover."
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
