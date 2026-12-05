library(leaflet)

create_map <- function(lat, lon) {
  leaflet() %>%
    addProviderTiles(provider = "Esri.WorldImagery") %>%
    setView(lng = lon, lat = lat, zoom = 16) %>% 
    addMarkers(lng = lon, lat = lat)
}