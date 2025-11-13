#====================================================
# The State of the Map Malawi Conference 2025
# Authored by Dickson Mbeya
# Email: dickmbeya@gmail.com
# Website: www.dicksonmbeya.com
# Date: 13 November 2025                              
#                                                                                             #
# Description:
# This script runs a number spatial data analysis tasks
# and plots different map types using tmap package.
#
# Requirements: 
# The following packages must be install prior
#   1. sf
#   2. tmap
#   3. dplyr
#   4. ggplot2
#   5. learnr
#
# Workflow:
#   1. Install packages
#   2. Import and preprocess data
#   3. Analyse data
#   4. Generate outputs
#====================================================

#----------------------------------------------------
# SECTION ZERO: GETTING STARTED WITH R
#
# Go through this section if you are new to R
#----------------------------------------------------

#install.packages(“remotes”)
remotes::install_github("dickson-mbeya/ r4gisrslearnr")

library(r4gisrslearnr)
learnr::available_tutorials(package = "r4gisrslearnr")
learnr::run_tutorial("intro_to_r", package = "r4gisrslearnr")


#----------------------------------------------------
# SETTING UP THE ENVIRONMENT FOR GIS
#----------------------------------------------------
setwd()
# 1. Set working directory ----
setwd("C:/Users/devmbeya/Documents/sotm2025")   # Change the file path to your working directory
getwd() # check the file path of the current directory


# 2. Install packages(libraries) ----
#install.packages("sf")       # vector data package
#install.packages("terra")    # raster data package
#install.packages("dplyr")    # tidyverse package for data frame manipulation
#install.packages("tmap")     # for making maps
#install.packages("leaflet")  # for interactive visualization of maps
#install.packages("ggplot2")  # tidyverse data visualization package

# 3. Load packages ----
library(sf)
library(terra)
library(dplyr)
library(tmap)
library(leaflet)
library(ggplot2)

#----------------------------------------------------
# SECTION ONE: VECTOR DATA MANIPULATION
#----------------------------------------------------


# 4. Import/read data -----
africa <- st_read("data/africa.shp")
africa <- st_read("data/africa.shp")
africa_project <- st_read("data/africa_project.shp")
africa_continent <- st_read("data/africa_continent.shp")
cities <- st_read("data/africa_capital_cities.shp")
roads <- st_read("data/africa_roads.shp")

# 5. Explore data ----
africa # print Africa sf

names(africa) # check column names, use the names() function

africa$geom # check coordinates of the polygon

africa$ADMIN # check values of ADMIN attribute

plot(africa) # basic plot: all attributes

plot(africa)

plot(africa$geometry) # basic plot: geometry

# 6. Data manipulation ----
# Select African countries with population greater than 20 million
# Use the dplyr's filter() function
population <- filter(africa, POP_EST > 20000000)

plot(population$geometry) # plot the selected polygons

plot(africa$geometry)

mw <- filter(africa, NAME_EN=="Malawi") # select Malawi

plot(mw$geometry) # plot mw's geometry

malawi_and_neighb <- filter(africa, NAME_EN == 'Malawi' | NAME_EN=="Zambia" | NAME_EN == "Mozambique" | NAME_EN == "Tanzania")

plot(malawi_and_neighb$geometry)

plot(cities$geometry)

#Select countries within the southern african region
southern_africa <- filter(africa, SUBREGION == 'Southern Africa')

# Plot south african countries
plot(southern_africa$geometry)

# 7. Spatial overlay operations : clipping ----
# Use the st_intersection() function
# Performs a geometric overlay between two spatial objects
# It finds the spatial area or features that overlap between them.

# st_intersection(x, y)
# x = first spatial layer (e.g., cities, roads, or polygons)
# y = second spatial layer (e.g., region boundary)
# Output = a new sf object containing only the geometries that exist in both x and y.

#Task: clip cities to Southern African countries


st_crs(cities) # Check coordinate reference system
st_crs(southern_africa) # Check coordinate reference system

# If crs differed
# cities <- st_transform(cities, st_crs(southern_africa))  cities takes southern_african crs

#cities <- st_transfrom(cities, 4326) assigning new projection to cities

southern_africa_cities <- st_intersection(x = cities, y=southern_africa)# clip all southern African cities

plot(southern_africa_cities$geometry, add=TRUE, col='blue', pch=16)

plot(cities$geometry, add=TRUE)

plot(africa$geometry, add=TRUE, border="red")

# 8. Distance operations: Buffer ----
# st_buffer(x, dist)
# creates a new geometry that represents all areas within a specified distance of 
# your input feature(s).
# x: your sf object (points, lines, or polygons)
# dist: buffer distance (in the units of the layer’s CRS)

st_crs(cities) # Check crs

# Assign new crs : 54016 for SINUSOIDAL projection(Equal area - Cylindrical projection)
projected_cities <- st_transform(cities, "ESRI:102011")

#Check CRS for Reprojected data
st_crs(projected_cities)

cities_buff_30km <- st_buffer(projected_cities, dist= 300000) #Create a 30km buffer
plot(cities_buff_30km$geometry)
plot(projected_cities$geometry, add=TRUE, col="blue")

#----------------------------------------------------
# SECTION TWO: CARTOGRAPHY
#----------------------------------------------------

# We will use the tmap map-making package
# tmap's tm_shape() function is the basic building block. 
# tm_shape() defines input data: vector or raster

tm_shape(africa)  +
  tm_polygons() +
  tm_borders()

# 1. Simple maps ----
# Add fill layer to Africa shape
tm_shape(africa) + 
  tm_fill() 

tm_shape(africa) + 
  tm_fill() +
  tm_borders()

tm_shape(africa) + 
  tm_polygons()

# Add border layer to Africa shape
tm_shape(africa) +
  tm_fill() + 
  tm_borders() + 
tm_shape(roads) + 
  tm_lines(col="red", lwd = 1) +
tm_shape(cities) + 
  tm_symbols(size = 0.5, col = "black")

# Add fill and border layers to Africa shape
tm_shape(africa) + 
  tm_fill() + 
  tm_borders() + 
  tm_shape(roads) + 
  tm_lines(col="red", lwd = 1)+
  tm_shape(cities) + 
  tm_symbols(size = 0.5, col = "black")


## Plot population for Africa
tm_shape(africa) + 
  tm_fill(fill="POP_EST")

tm_shape(africa) + 
  tm_fill(fill="POP_EST")

# 2. Make a choropleth map
tm_shape(africa_project) +
  tm_polygons(fill = "POP_DEN", fill.scale = tm_scale(values ="GnBu"),
              fill.legend = tm_legend(title = "Persons Per Sq. Km", 
                                      position = tm_pos_in("left", "bottom")))
  
  
tm_shape(africa_project) + 
  tm_polygons(fill = "POP_DEN", fill.scale = tm_scale(values="GnBu"),
              fill.legend = tm_legend(title ="Persons Per Sq. Km", 
                                      position = tm_pos_in("left", "bottom")))


africa_pop_density <- tm_shape(africa_project) + 
  tm_polygons(fill = "POP_DEN", 
              fill.scale = tm_scale_intervals(values = "PuRd", breaks = c(3, 30, 83, 156, 224, 509)),
              fill.legend = tm_legend(title ="Persons Per Sq. Km", 
                                      position = tm_pos_in("left", "bottom"))) +
  tm_shape(africa_continent) + 
  tm_borders(lwd=2) + 
  tm_title("POPULATION OF AFRICA") +
  tm_scale_bar()+
  tm_graticules() + 
  tm_logo("data/r.png", position = c("right", "top"),height=1) + 
  tm_logo("data/sotm.png", position = c("left", "top"),height=3)

#Plot the map
africa_pop_density

tmap_save(africa_pop_density, "Population of African Countries.png")
tmap_save(africa_pop_density, "Population of African Countries.png")

#----------------------------------------------------
# SECTION THREE: RASTER DATA MANIPULATION
#----------------------------------------------------
# Colors: #B4A2F2, #021826 for frame bg,#89D9BB for buble points, #262625 for
# map body, #F2F2F2 for africa continent bnd 

africa_topo <- tm_shape(africa_project) + 
  tm_graticules(lwd=0.1, alpha=0.4, labels.fontface="bold") +
  tm_fill(fill="#262625") +
  tm_borders() + 
  tm_shape(africa_continent) + 
  tm_borders(lwd=2, col = "#F2F2F2") + 
  tm_shape(cities) + 
  tm_symbols(fill = "#89D9BB", size = 0.5) +
  tm_text("CITY_NAME", size = 0.6, xmod = 1.4, ymod = 0.8, 
          fontface = "bold", alpha=0.5, col = "white")+
  tm_title("AFRICA", color = "#89D9BB",
           position =c(0.05, 0.4), fontface = "bold", size = 2.5,
           bg.color = "#021826") + 
  tm_title("Capital Cities", color = "#89D9BB",
           position =c(0.1, 0.3), fontface = "bold", size = 1,
           bg.color = "#021826") + 
  tm_layout(bg.color = "#021826") + 
  tm_credits("Cartographer: Dickson Mbeya\nDate: 13 November 2025",
             fontface = "italic",
             position = c("left", "bottom"),
             size = 0.6, color ="#F2F2F2", bg.color = "#021826") + 
  tm_credits("#SOTMMalawi2025 #OSMMalawi",
             fontface = "italic",
             position = c("left", "bottom"),
             size = 0.8, color ="#F2F2F2", bg.color = "#021826") +
  tm_logo("data/r.png", position = c("right", "top"),height=1) + 
  tm_logo("data/sotm.png", position = c("left", "top"),height=3)

africa_topo
tmap_save(africa_topo, "African Capital Cities.png")

#----------------------------------------------------
# SECTION FOUR: RASTER DATA MANIPULATION
#----------------------------------------------------


