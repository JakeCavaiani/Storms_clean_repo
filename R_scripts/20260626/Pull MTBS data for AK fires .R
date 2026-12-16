# =================================== Objectives =================================
#
# Pull MTBS data for AK fires 
# 
# Status: 
#
# Review status: 

# Notes: 
# 
# 
# ============================= Authorship ===========================
# Author: Jake Cavaiani
# 12 October 2026

# ============================ Libraries ===========================
# install.packages("devtools")
# library(devtools)
# devtools::install_github("DOI-USGS/streamMetabolizer")

rm(list=ls(all=TRUE))

library(pacman)
p_load(httr,
       sf,
       dplyr, 
       leaflet,
       DT,
       nhdplusTools)

# Sample point
pt_sf <- st_sf(name = "French Creek sample",
               geometry = st_sfc(st_point(c(-146.916022, 64.606912)), crs = 4326))

# Get HUC12
huc12 <- get_huc(AOI = pt_sf, type = "huc12")
print(huc12)

# Make sure it's in 4326 for leaflet
huc12 <- st_transform(huc12, 4326)

# Plot
leaflet() %>%
  addProviderTiles(providers$Esri.WorldTopoMap, group = "Topo") %>%
  addProviderTiles(providers$Esri.WorldImagery, group = "Satellite") %>%
  addPolygons(data = huc12,
              fill = TRUE, fillColor = "steelblue", fillOpacity = 0.3,
              color = "black", weight = 2,
              popup = paste0("<b>HUC12 ", huc12$huc12, "</b><br>", huc12$name)) %>%
  addCircleMarkers(data = pt_sf, radius = 6, color = "blue",
                   fillColor = "cyan", fillOpacity = 1, weight = 2,
                   popup = "French Creek sample") %>%
  addLayersControl(baseGroups = c("Topo", "Satellite"))
