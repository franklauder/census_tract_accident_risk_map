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
