# camera locations 

library(sf)
library(tmap)

cpoints<- st_read(here("Data", "Spatial", "points_lonlat.shp"))

cams <- st_read(here("Data", "Spatial", "CT_locs.gpx"))

tm_shape(cams)+tm_dots()
ttmp()


