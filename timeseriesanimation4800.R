#goal: build a time-series animation to show the 
#St. Vrain Creek watershed with the Calwood Fire perimeter

#install packages
install.packages("gganimate")
library(gganimate)
install.packages("sf")
library(sf)
install.packages("ggplot2")
library(ggplot2)

#first, download Calwood Fire perimeter shapefile data 
#source: MTBS.gov
shapefile <- st_read("/Users/brittonmiller/Downloads/interagency/InteragencyFirePerimeterHistory.shp")
#check geometry of the Calwood Fire perimeter 
head(shapefile$geometry)
#check CRS 
st_crs(shapefile)
#CRS = WGS84 

#next, download watershed shapefile data 
#source: USGS National Hydrography Dataset (HD) 
st_layers("/Users/brittonmiller/Downloads/HRNHDPlusRasters1019/elev_source.gdb")
watersheds <- st_read("/Users/brittonmiller/Downloads/HRNHDPlusRasters1019/elev_source.gdb", layer = "elev_clip")
#check CRS
st_crs(watersheds)
#CRS = USA_Contiguous_Albers_Equal_Area_Conic_USGS_version 

#are the CRS the same?
st_crs(shapefile) == st_crs(watersheds)
#returns FALSE so must transform the coordinate reference systems to match. 
#transform fire data to watershed data CRS
fire_transformed <- st_transform(shapefile, crs = st_crs(watersheds))
#check 
st_crs(fire_transformed) == st_crs(watersheds)
#TRUE 

#make static plot of Calwood Fire perimeter + watershed

plot(st_geometry(watersheds), border = "blue")
plot(st_geometry(fire_transformed), col = "red")

#fire too small to be visible on the watershed map? 
#must zoom in to the Calwood Fire 
st_bbox

#import daily/dynamic fire perimeters for animation
fire_perimeters_daily <- st_read("/Users/brittonmiller/Downloads/WFIGS_Interagency_Perimeters_-8845918407708086874/Perimeters.shp")
install.packages("dplyr")
library(dplyr)
head(fire_perimeters_daily)


calwood_perimeters <- fire_transformed%>%
  filter(INCIDENT == "Calwood")



#check crs
st_crs(calwood_perimeters)
st_crs(watersheds) == st_crs(calwood_perimeters)
#transformed
calwood_transformed <- st_transform(calwood_perimeters, crs = st_crs(watersheds))
st_crs(watersheds) == st_crs(calwood_transformed)

#build time-series animation 

#view polygon of calwood fire
plot(st_geometry(calwood_perimeters))

calwood_zoom <- st_bbox(calwood_perimeters)

animation <- ggplot() +
  geom_sf(data = watersheds, fill = NA, color = "darkblue", size = 1) +
  geom_sf(data = calwood_perimeters, aes(), fill = "red", alpha = 0.7) +
  coord_sf(xlim = calwood_zoom[c("xmin", "xmax")], ylim = calwood_zoom[c("ymin", "ymax")]) +
  labs(title = 'Cal-Wood Fire Progression',
       subtitle = 'Date: ') +
  transition_time(time = poly_Polyg)

install.packages("tidyr")
library(tidyr)

calwood_perimeters$poly_Polyg <- as.Date(calwood_perimeters$poly_Polyg)
calwood_perimeters <- calwood_perimeters %>%
  drop_na(poly_Polyg)

rendered_animation <- animate(animation, fps = 10, renderer = gifski_renderer())
nrow(calwood_perimeters)


anim_save("calwood_animation.gif", animation)

??animate

----------------
  
  

plot(shapefile$geometry, col = "red", main = "All Fire Perimeters")

