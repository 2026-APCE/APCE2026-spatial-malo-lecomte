# course Advanced Population and Community Ecology (APCE) -  2025
# Spatial analysis in R 
# Han Olff nov 2025


#--------------------------01 Set up the environment ----
# clear the working environment
rm(list = ls())
# run the setup script for user-defined functions and Google Sheets authentication
source(here::here("scripts", "01-setup.R"))
# authenticate Google Sheets access
gsheets_auth()  # change in your own email address
# set the working directory where your GIS data are located
setwd("/Users/malo/Desktop/APCE 2026/APCE2026GIS")

# restore the libraries of the project 
renv::restore()

# load the different libraries
library(terra)       # for working with raster data (although it also deals with vector data)
library(tidyterra)   # for adding terra objects to ggplot
library(ggspatial)  # for scale bars
library(sf)          # for vector data objects
library(tidyverse)   # ggplot, dplyr etc
library(scales)      # for oob (out of bounds) scale
library(ggnewscale) # for using multiple color fill scales in ggplot
library(patchwork)  # for combining multiple ggplots in one panel plot
library(psych)     # for visualising correlation of multiple factors
library(wesanderson) # pretty colors
library(paletteer)   #pretty colors 
library(vegan)       #for pca 


# load the vector data for the Serengeti ecosystem
sf::st_layers("./2022_protected_areas/protected_areas.gpkg") # show which layers are in the geopackage
protected_areas<-terra::vect("./2022_protected_areas/protected_areas.gpkg",
                             layer="protected_areas_2022") # read protected area boundaries)

sf::st_layers("./2022_rivers/rivers_hydrosheds.gpkg")
rivers<-terra::vect("./2022_rivers/rivers_hydrosheds.gpkg",
                    layer="rivers_hydrosheds")
map1 <- ggplot() +
  tidyterra::geom_spatvector(data=protected_areas, fill=NA, linewidth=1, col="black")
map1
map1 +
  tidyterra::geom_spatvector(data=rivers,
                           col="blue",linewidth=0.5) 

sf::st_layers("./lakes/lakes.gpkg")
lakes<-terra::vect("./lakes/lakes.gpkg",
                   layer="lakes")  
map1 +
  tidyterra::geom_spatvector(data=lakes,
                           fill="lightblue",linewidth=0.5)

                       

# read your study area !! check if this matches indeed the name of your area
studyarea1<-terra::vect("/Users/malo/Desktop/APCE 2026/APCE2026GIS/_MyData/aoi1/malo-lecomte-aoi1/malo-lecomte-aoi1.shp")
studyarea2<-terra::vect("/Users/malo/Desktop/APCE 2026/APCE2026GIS/_MyData/aoi2/malo-lecomte-aoi2/malo-lecomte-aoi2.shp")
studyarea1_utm <- terra::project(studyarea1, terra::crs("EPSG:32736"))
studyarea2_utm <- terra::project(studyarea2, terra::crs("EPSG:32736"))
saExt1 <- terra::ext(studyarea1_utm)
saExt2 <- terra::ext(studyarea2_utm)
xlimits1 <- c(terra::xmin(saExt1), terra::xmax(saExt1))
ylimits1 <- c(terra::ymin(saExt1), terra::ymax(saExt1))
xlimits2 <- c(terra::xmin(saExt2), terra::xmax(saExt2))
ylimits2 <- c(terra::ymin(saExt2), terra::ymax(saExt2))


 # load the raster data for the whole ecosystem
woodybiom_aoi1<-terra::rast("./2016_WoodyVegetation/TBA_gam_utm36S.tif")
elevation_aoi1<-terra::rast("/Users/malo/Desktop/APCE 2026/APCE2026GIS/_MyData/aoi1/elevation/elevation.tif")


# inspect the data 
class(protected_areas)
class(woodybiom_aoi1)
# plot the woody biomass map for aoi1
woody_map<-ggplot() +
  tidyterra::geom_spatraster(data=woodybiom_aoi1) +
  scale_fill_gradientn(colours=rev(terrain.colors(6)),
                       limits=c(0.77,6.55),
                       oob=squish, #puts out of bounds values to min or max set in limit 
                       name="TBA m2/ha") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=1, col="black") +
  tidyterra::geom_spatvector(data=studyarea1,
                             fill=NA,linewidth=1,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="woody biomass 2016") +
  coord_sf(xlimits1,ylimits1,datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
woody_map  

#rain trends 
rain_trend <- read_csv("/Users/malo/Desktop/APCE 2026/APCE2026GIS/_MyData/aoi2/rainfall/rainfalltrend_2001_2026_aoi2.csv")

rain_trend<- rain_trend |> 
  rename(rain_mm= undefined) |>
  filter( year< 2026)

rainfall_plot <- ggplot(rain_trend, aes(x = year, y = rain_mm)) +
  geom_point(size = 1.5, color = "blue") +
  geom_line(linewidth = 0.8, color = "light blue") +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = TRUE,
    color = "red"
  ) +
  labs(
    title = "Annual rainfall over time",
    x = "Year",
    y = "Rainfall (mm)"
  ) +
  theme_classic() +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_line(color = "grey80"),
    panel.grid.minor.y = element_line(color = "grey90")
  ) +
  geom_vline(xintercept=2016, linetype="dotted")

rainfall_plot

ggsave(
  here::here("figures", "rainfall_trend.png"),
  plot = rainfall_plot,
  width = 25, height = 18, units = "cm", dpi = 300
)

#-----------------02 map making----------
# make elevation map  
elevation_map<-ggplot() +
  tidyterra::geom_spatraster(data=elevation_aoi1) +
  scale_fill_gradientn(colours=terrain.colors(10),
                       limits=c(500,2100),
                       oob=squish,
                       name="meters") +
    guides(
    fill = guide_colourbar(
      barheight = unit(4, "cm"),
      barwidth = unit(0.5, "cm")
    ))+
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=1, col="black") +
  tidyterra::geom_spatvector(data=studyarea1,
                             fill=NA,linewidth=1,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="Elevation") +
  coord_sf(xlimits1,ylimits1,datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
elevation_map  

# combine the maps with patchwork
all_maps<-woody_map +elevation_map +
  patchwork::plot_layout(ncol=2)
all_maps
ggsave(
  here::here("figures", "allmaps.png"),
  plot = all_maps,
  width = 18, height = 18, units = "cm", dpi = 300
)


############################
### explore your study area

# create 250 random points in your study area
set.seed(123)
rpoints <- terra::spatSample(studyarea2, size = 250, 
                             method = "random")
rpoints_utm <- terra::project(rpoints, terra::crs(studyarea2_utm))
plot(rpoints_utm, col = "red", pch = 20, cex = 1.5)

# plot the points
rpoints_map_aoi2<-ggplot() +
  tidyterra::geom_spatvector(data=rpoints_utm, size=0.5) +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="250 random points") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
rpoints_map_aoi2

# plot the woody biomass for the study area
woody_aoi2<-terra::crop(woodybiom_aoi1,saExt2) # crop to study area
class(woody_aoi2)
woody_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=woody_aoi2) +
  scale_fill_gradientn(colours=rev(terrain.colors(6)),
                       limits=c(0.77,6.55),
                       oob=squish,
                       name="TBA/ha") +
    guides(
    fill = guide_colourbar(
      barheight = unit(4, "cm"),
      barwidth = unit(0.5, "cm")
    ))+
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=1) +
  labs(title="Woody biomass") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
woody_map_aoi2

# plot elevation map for the study area
elevation_aoi2<-terra::crop(elevation_aoi1,saExt2) # crop to study area 2
terra::minmax(elevation_aoi2)
terra::hist(elevation_aoi2)

elevation_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=elevation_aoi2) +
  scale_fill_gradientn(colours=terrain.colors(6),
                       limits=c(1200,1900),
                       oob=squish,
                       name="meters") +
      guides(
    fill = guide_colourbar(
      barheight = unit(4, "cm"),
      barwidth = unit(0.5, "cm")
    ))+
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="Elevation") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
elevation_map_aoi2

### continue for the layers that you have generated yourself 
### and downloaded from Earth Engine and you have put in your folder ./MyData

# plot distance to river for the study area
dist2river_aoi2<-terra::rast("./_MyData/aoi2/river/DistanceToRiver_aoi2.tif")
terra::minmax(dist2river_aoi2)
terra::hist(dist2river_aoi2)

dist2river_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=dist2river_aoi2) +
  scale_fill_gradientn(colours=wesanderson::wes_palette("Zissou1", 10, type = "continuous"),
                       limits=c(1,15000),
                       oob=squish,
                       name="meters") +
      guides(
    fill = guide_colourbar(
      barheight = unit(4, "cm"),
      barwidth = unit(0.5, "cm")
    ))+
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="Dist2river") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
dist2river_map_aoi2

# burning frequency map from 2001 - 2016 (restrict to 2016 as that is year of woody area)
burnfreq_aoi2<-terra::rast("./_MyData/aoi2/fire/FireFreq_2001-2016_aoi2.tif")
terra::global(burnfreq_aoi2, fun = c("min", "max"), na.rm = TRUE)
terra::hist(burnfreq_aoi2)

burnfreq_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=burnfreq_aoi2) +
  scale_fill_gradientn(colours=RColorBrewer::brewer.pal(9, "Reds"),
                       limits=c(0,15),
                       oob=squish,
                       name="years burnt") +
      guides(
    fill = guide_colourbar(
      barheight = unit(4, "cm"),
      barwidth = unit(0.5, "cm")
    ))+
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="Fire frequency") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
burnfreq_map_aoi2

# last year burnt (restrict to 2016 as that is year of woody area)
lastburn_aoi2<-terra::rast("./_MyData/aoi2/fire/YearLastBurned_2001-2016_aoi2.tif")
terra::global(lastburn_aoi2, fun = c("min", "max"), na.rm = TRUE)

lastburn_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=lastburn_aoi2) +
  scale_fill_gradientn(colours=paletteer::paletteer_c("ggthemes::Sunset-Sunrise Diverging", 15),
                       limits=c(2001,2016),
                       oob=squish,
                       name="year") +
      guides(
    fill = guide_colourbar(
      barheight = unit(4, "cm"),
      barwidth = unit(0.5, "cm")
    ))+
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="Last fire") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
lastburn_map_aoi2

# annual rainfall
annual_rainfall_aoi2<-terra::rast("./_MyData/aoi2/rainfall/ChirpsAnnualRainfall2001_2016_aoi2.tif")
terra::global(annual_rainfall_aoi2, fun = c("min", "max"), na.rm = TRUE)
terra::hist(annual_rainfall_aoi2)

annual_rainfall_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=annual_rainfall_aoi2) +
  scale_fill_gradientn(colours=RColorBrewer::brewer.pal(9, "YlGnBu"),
                       limits=c(700,1000),
                       oob=squish,
                       name="mm") +
      guides(
    fill = guide_colourbar(
      barheight = unit(4, "cm"),
      barwidth = unit(0.5, "cm")
    ))+
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="Annual rainfall") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
annual_rainfall_map_aoi2

# soil cation exchange capacity (CEC)
cec_aoi2<-terra::rast("./_MyData/aoi2/soilFertility/CEC_aoi2.tif")
terra::global(cec_aoi2, fun = c("min", "max"), na.rm = TRUE)
terra::hist(cec_aoi2)

cec_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=cec_aoi2) +
  scale_fill_gradientn(colours=paletteer::paletteer_c("ggthemes::Green-Gold", 30),
                       limits=c(120,300),
                       oob=squish,
                       name="CEC") +
      guides(
    fill = guide_colourbar(
      barheight = unit(4, "cm"),
      barwidth = unit(0.5, "cm")
    ))+
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="Soil fertility") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
cec_map_aoi2

# evi
evi_aoi2<-terra::rast("./_MyData/aoi2/evi/Mean_EVI_2001_2016_aoi2.tif")
terra::global(evi_aoi2, fun = c("min", "max"), na.rm = TRUE)
terra::hist(evi_aoi2)

evi_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=evi_aoi2) +
  scale_fill_gradientn(colours=paletteer::paletteer_c("ggthemes::Classic Area Green", 20),
                       limits=c(2100,3500),
                       oob=squish,
                       name="EVI") +
      guides(
    fill = guide_colourbar(
      barheight = unit(4, "cm"),
      barwidth = unit(0.5, "cm")
    ))+
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="EVI") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
evi_map_aoi2

# landform:hills
hills_aoi2<-terra::rast("/Users/malo/Desktop/APCE 2026/APCE2026GIS/_MyData/aoi2/landform/hills_aoi2.tif")
hills_aoi2<-terra::as.factor(hills_aoi2)
levels(hills_aoi2) <- data.frame(ID = c(0, 1), Landform = c("plains", "hills"))

hills_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=hills_aoi2) +
  scale_fill_manual(values = c("plains" = "darkgreen", "hills" = "brown"),
                    name = "Hills") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="Hills") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
hills_map_aoi2

# landform:valleys
valleys_aoi2<-terra::rast("/Users/malo/Desktop/APCE 2026/APCE2026GIS/_MyData/aoi2/landform/valleys_aoi2.tif")
valleys_aoi2<-terra::as.factor(valleys_aoi2)
levels(valleys_aoi2) <- data.frame(ID = c(0, 1), Landform = c("other", "valleys"))

valleys_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=valleys_aoi2) +
  scale_fill_manual(values = c("other" = "green", "valleys" = "orange"),
                    name = "valleys") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="Valleys") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
valleys_map_aoi2

#landforms combined
# Combine landform rasters
landforms_aoi2 <- terra::ifel(
  hills_aoi2 == 1, 1,
  terra::ifel(valleys_aoi2 == 1, 2, 3)
)
# Convert to categorical raster
landforms_aoi2 <- terra::as.factor(landforms_aoi2)
# Assign category labels
levels(landforms_aoi2) <- data.frame(
  ID = c(1, 2, 3),
  Landform = c("hills", "valleys", "plains")
)

landforms_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=landforms_aoi2) +
  scale_fill_manual(values = c("plains" = "darkgreen", "valleys" = "orange", "hills"="brown"),
                    name = "") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="Landforms") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
landforms_map_aoi2



# core_protected_areas  map 
#as the whole reserve is in protected area we will just mention in text as a map would be one color

# combine the maps with patchwork / expand the figure with more maps for which you download the data
all_maps_aoi2<- ( woody_map_aoi2+ rpoints_map_aoi2 + elevation_map_aoi2 +annual_rainfall_map_aoi2 + dist2river_map_aoi2 + 
  cec_map_aoi2 + evi_map_aoi2 + burnfreq_map_aoi2 + lastburn_map_aoi2 + landforms_map_aoi2)+
  patchwork::plot_layout(ncol = 3) &
  theme(
    legend.position = "right",
    legend.justification = "top",
    legend.title = element_text(size = 9),
    legend.text = element_text(size = 8),
    legend.key.height = unit(0.5, "cm"),
    plot.title = element_text(size = 12),
    plot.margin = margin(4, 4, 4, 4)
  )

all_maps_aoi2

ggsave(
  here::here("figures", "all_maps_aoi2.png"),
  plot = all_maps_aoi2,
  width = 30, height = 28 , units = "cm", dpi = 300
)

#########################
# extract your the values of the different raster layers to the points
elevation_points <- terra::extract(elevation_aoi2, rpoints_utm)
rainfall_points <- terra::extract(annual_rainfall_aoi2, rpoints_utm)
hills_points <- terra::extract(hills_aoi2, rpoints_utm)
valleys_points <- terra::extract(valleys_aoi2, rpoints_utm)
dist2river_points <- terra::extract(dist2river_aoi2, rpoints_utm)
cec_points <- terra::extract(cec_aoi2, rpoints_utm)
evi_points <- terra::extract(evi_aoi2, rpoints_utm)
firefreq_points <- terra::extract(burnfreq_aoi2, rpoints_utm)
yearburnt_points <- terra::extract(lastburn_aoi2, rpoints_utm)
woody_points <- terra::extract(woody_aoi2, rpoints_utm)

# merge the different variable into a single table
# use woody biomass as the last variable
pointdata <- cbind(
  elevation_points[,2], 
  rainfall_points[,2], 
  hills_points[,2], 
  valleys_points[,2], 
  dist2river_points[,2], 
  cec_points[,2], 
  evi_points[,2],
  firefreq_points[,2], 
  yearburnt_points[,2], 
  woody_points[,2] 
) |>  as_tibble(pointdata)
names(pointdata) <- c("elevation", "rainfall", "hills", "valleys",
                    "dist2river","cec", "evi", "FireFreq", "YearBurnt",
                    "woody_tba")
pointdata <- pointdata[complete.cases(pointdata),]
write_csv(pointdata,here::here("data", "pointdata.csv"))

# plot how woody cover is predicted by different variables
# Create a correlation panel plot
pairs_panel <-psych::pairs.panels(
  pointdata ,
  method = "pearson",     # Correlation method (use "spearman" for rank correlation)
  hist.col = "lightblue",  # Color for histograms
  density = TRUE,          # Add density plots
  ellipses = F,         # Add correlation ellipses
  lm = TRUE,                # Add linear regression lines
  stars=T
)
pairs_panel
# where pos of var on diag intersect shows their regression and the mirror is their significance 
# make long format
png(
  filename = here::here("figures", "pairs_panel_plot.png"),
  width = 25,
  height = 18,
  units = "cm",
  res = 300
)

psych::pairs.panels(
  pointdata,
  method = "pearson",
  hist.col = "lightblue",
  density = TRUE,
  ellipses = FALSE,
  lm = TRUE,
  stars = TRUE
)

dev.off()

pointdata_long<-pivot_longer(data=pointdata,
                             cols = elevation:YearBurnt, # all except woody
                             names_to ="pred_var",
                             values_to = "pred_val")
pointdata_long

# panel plot
panelPlot <-ggplot(data=pointdata_long, mapping=aes(x=pred_val,y=woody_tba,group=pred_var)) +
  geom_point() +
  geom_smooth(method = "lm",
    formula = y ~ x) +
  ylim(0,15) +
  facet_wrap(~pred_var,scales="free")+
labs (x="Predictor value",y="Woody cover (TBA/ha)")
panelPlot

ggsave(
  here::here("figures", "panelPlot.png"),
  plot = panelPlot,
  width = 25, height = 18, units = "cm", dpi = 300
)

# do a pca
# Load the vegan package
library(vegan)
# Perform PCA using the rda() function
pca_result <- vegan::rda(pointdata,
                         scale = TRUE)

# Display a summary of the PCA
summary(pca_result)

# Plot the PCA
plot(pca_result, scaling = 2, type="n", xlab="",ylab="")  # Use scaling = 1 for distance preservation, scaling = 2 for correlations

# Add points for samples
points(pca_result, display = "sites", pch=pointdata$CorProtAr+1, col = pointdata$hills+1, bg = "blue", cex = 1)

# Add arrows for variables
arrows(0, 0, scores(pca_result, display = "species")[, 1], scores(pca_result, display = "species")[, 2], 
       length = 0.1, col = "red")

# Label the variables with arrows
text(scores(pca_result, display = "species")[, 1], scores(pca_result, display = "species")[, 2], 
     labels = colnames(pointdata), col = "red", cex = 0.8, pos = 4)

# Add axis labels and a title
title(main = "PCA Biplot")
xlabel <- paste("PC1 (", round(pca_result$CA$eig[1] / sum(pca_result$CA$eig) * 100, 1), "%)", sep = "")
ylabel <- paste("PC2 (", round(pca_result$CA$eig[2] / sum(pca_result$CA$eig) * 100, 1), "%)", sep = "")
title(xlab=xlabel)
title(ylab=ylabel)

# add contours for woody cover
vegan::ordisurf(pca_result, pointdata$woody_tba, add = TRUE, col = "green4") 

# Extract variable scores for the first two PCA axes
loadings <- vegan::scores(
  pca_result,
  display = "species",
  choices = 1:2,
  scaling = 2
)

# Convert to data frame
loadings <- as.data.frame(loadings)

# Add variable names
loadings$variable <- rownames(loadings)

# Inspect all loadings
print(loadings)

# Sort by absolute contribution to PC1
loadings |>
  dplyr::select(variable, PC1, PC2) %>%
  dplyr::arrange(desc(abs(PC1)))