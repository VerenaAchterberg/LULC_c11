
library(terra) 
library(sf)  

library(tidyverse)
library(tidyr)  
library(dplyr)  
library(ggplot2)  
library(landscapemetrics)

library(raster)
library(scales)
library(readxl)

library(ggalluvial)

getwd()
setwd("/home/verena/Documents/Project/WorkSpace/Data/Municipalities")
setwd("/home/verena/Documents/Project/WorkSpace/Data")

# Define years
year_1985to2025 <- paste0(1985:2025)


# Load rasters
BinaryFiles_forest <- list.files(
  "Forest_Binary",
  pattern = "forest.*_binary\\.tif$",
  full.names = TRUE
)

BinaryFiles_forest 

# Assign layer names
names(BinaryFiles_forest) <- as.character(year_1985to2025)

BinaryFiles_forest <- rast(BinaryFiles_forest)
res(BinaryFiles_forest)
crs(BinaryFiles_forest)
names(BinaryFiles_forest)

# create 90m and 600m grid

    #90 m grid
forest_90m <- aggregate(
  BinaryFiles_forest,
  fact = 3,
  fun = "sum",
  na.rm = FALSE
)

    #600 m grid
forest_600m <- aggregate(
  BinaryFiles_forest,
  fact = 20,
  fun = "sum",
  na.rm = FALSE
)

plot(forest_90m)
plot(forest_600m)

# Forest cover in hectares                #not sure if turning into ha is good idea
forest_90m_ha <- forest_90m * 0.09
forest_600m_ha <- forest_600m * 0.09

#test
plot(forest_90m_ha[["mapbiomas_c11_atlantic_forest_1986"]])
plot(forest_600m_ha[["mapbiomas_c11_atlantic_forest_1986"]])

plot(forest_90m[["mapbiomas_c11_atlantic_forest_1986"]])
plot(forest_600m[["mapbiomas_c11_atlantic_forest_1986"]])


head(forest_90m_ha)

#tried to turn into dataframe but too much data, hence keep working with map

calculate_decadal_change <- function(forest) {
  
  changes <- c(
    forest[["mapbiomas_c11_atlantic_forest_1995"]] - forest[["mapbiomas_c11_atlantic_forest_1986"]],
    forest[["mapbiomas_c11_atlantic_forest_2005"]] - forest[["mapbiomas_c11_atlantic_forest_1996"]],
    forest[["mapbiomas_c11_atlantic_forest_2015"]] - forest[["mapbiomas_c11_atlantic_forest_2006"]],
    forest[["mapbiomas_c11_atlantic_forest_2025"]] - forest[["mapbiomas_c11_atlantic_forest_2016"]]
  )
  
  names(changes) <- c(
    "change_1986_1995",
    "change_1996_2005",
    "change_2006_2015",
    "change_2016_2025"
  )
  
  return(changes)
}


# 90 m grid
change_90m <- calculate_decadal_change(forest_90m_ha)

# 600 m grid
change_600m <- calculate_decadal_change(forest_600m_ha)

#test
plot(change_600m[["change_1986_1995"]])
plot(change_90m[["change_1986_1995"]])

##split into increase, decrease, no change

# create function

classify_change <- function(forest, changes, threshold) {
  
  start_years <- c("mapbiomas_c11_atlantic_forest_1986", "mapbiomas_c11_atlantic_forest_1996", "mapbiomas_c11_atlantic_forest_2006", "mapbiomas_c11_atlantic_forest_2016")
  
  categories <- lapply(1:4, function(i) {
    
    start_forest <- forest[[start_years[i]]]
    change <- changes[[i]]
    
    ifel(
      abs(change) <= threshold * start_forest,
      0,
      ifel(change > 0, 1, -1)
    )
    
  })
  
  categories <- rast(categories)
  
  names(categories) <- c(
    "category_1986_1995",
    "category_1996_2005",
    "category_2006_2015",
    "category_2016_2025"
  )
  
  return(categories)
}


#13%

# 90 m grid
category_90m_13 <- classify_change(
  forest_90m_ha,
  change_90m,
  threshold = 0.13
)

# 600 m grid
category_600m_13 <- classify_change(
  forest_600m_ha,
  change_600m,
  threshold = 0.13
)

###stopped here and continued with other idea











