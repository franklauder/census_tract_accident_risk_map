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
