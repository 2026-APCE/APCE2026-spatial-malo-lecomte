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
                       oob=squish,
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

# make elevation map  
elevation_map<-ggplot() +
  tidyterra::geom_spatraster(data=elevation_aoi1) +
  scale_fill_gradientn(colours=terrain.colors(10),
                       limits=c(500,2100),
                       oob=squish,
                       name="meters") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=1, col="black") +
  tidyterra::geom_spatvector(data=studyarea1,
                             fill=NA,linewidth=1,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="elevation") +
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
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=1) +
  labs(title="woody biomass") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
woody_map_aoi2

# plot elevation map for the study area
elevation_aoi2<-terra::crop(elevation_aoi1,saExt2) # crop to study area 2
terra::minmax(elevation_aoi2)

elevation_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=elevation_aoi2) +
  scale_fill_gradientn(colours=terrain.colors(6),
                       limits=c(1000,2000),
                       oob=squish,
                       name="meters") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="elevation") +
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

dist2river_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=dist2river_aoi2) +
  scale_fill_gradientn(colours=wesanderson::wes_palette("Zissou1", 10, type = "continuous"),
                       limits=c(1,10000),
                       oob=squish,
                       name="meters") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="dist2river") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
dist2river_map_aoi2

# burning frequency map from 2001 - 2026
burnfreq_aoi2<-terra::rast("./_MyData/aoi2/fire/FireFreq_2001-2026_aoi2.tif")
terra::global(burnfreq_aoi2, fun = c("min", "max"), na.rm = TRUE)

burnfreq_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=burnfreq_aoi2) +
  scale_fill_gradientn(colours=RColorBrewer::brewer.pal(9, "Reds"),
                       limits=c(1,25),
                       oob=squish,
                       name="years burnt") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="burn frequency") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
burnfreq_map_aoi2

# annual rainfall
annual_rainfall_aoi2<-terra::rast("./_MyData/aoi2/rainfall/ChirpsAnnualRainfall2001_2016_aoi2.tif")

annual_rainfall_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=annual_rainfall_aoi2) +
  scale_fill_gradientn(colours=RColorBrewer::brewer.pal(9, "YlGnBu"),
                       limits=c(1,2000),
                       oob=squish,
                       name="mm") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="annual rainfall") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
annual_rainfall_map_aoi2

# soil cation exchange capacity (CEC)
cec_aoi2<-terra::rast("./_MyData/aoi2/soilFertility/CEC_aoi2.tif")

cec_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=cec_aoi2) +
  scale_fill_gradientn(colours=terrain.colors(6),
                       limits=c(1,300),
                       oob=squish,
                       name="CEC") +
  tidyterra::geom_spatvector(data=protected_areas,
                             fill=NA,linewidth=0.5) +
  tidyterra::geom_spatvector(data=studyarea2,
                             fill=NA,linewidth=0.5,col="red") +
  tidyterra::geom_spatvector(data=lakes,
                             fill="lightblue",linewidth=0.5) +
  tidyterra::geom_spatvector(data=rivers,
                             col="blue",linewidth=0.5) +
  labs(title="soil fertility") +
  coord_sf(xlimits2,ylimits2,expand=F,
           datum = sf::st_crs(32736)) +
  theme(axis.text = element_blank(),
        axis.ticks = element_blank()) +
  ggspatial::annotation_scale(location="bl",width_hint=0.2)
cec_map_aoi2

# evi
evi_aoi2<-terra::rast("./_MyData/aoi2/evi/Mean_EVI_2001_2016_aoi2.tif")

evi_map_aoi2<-ggplot() +
  tidyterra::geom_spatraster(data=evi_aoi2) +
  scale_fill_gradientn(colours=terrain.colors(6),
                       limits=c(1,10000),
                       oob=squish,
                       name="EVI") +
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

# core_protected_areas  map 

# combine the maps with patchwork / expand the figure with more maps for which you download the data
all_maps_aoi2<-rpoints_map_aoi2 +woody_map_aoi2 +elevation_map_aoi2 + dist2river_map_aoi2 + 
  burnfreq_map_aoi2 + annual_rainfall_map_aoi2 + cec_map_aoi2 + evi_map_aoi2
  patchwork::plot_layout(ncol=3)
all_maps_aoi2

ggsave(
  here::here("figures", "all_maps_wholeEcosystem.png"),
  plot = all_maps_aoi2,
  width = 18, height = 18, units = "cm", dpi = 300
)

#########################
# extract your the values of the different raster layers to the points


# merge the different variable into a single table
# use woody biomass as the last variable

# plot how woody cover is predicted by different variables
# Create a correlation panel plot

# make long format

# panel plot

# do a pca
# Load the vegan package
library(vegan)
# Perform PCA using the rda() function

# Display a summary of the PCA
summary(pca_result)

# Plot the PCA

# Add points for samples

# Add arrows for variables

# Label the variables with arrows

# Add axis labels and a title

# add contours for woody cover
