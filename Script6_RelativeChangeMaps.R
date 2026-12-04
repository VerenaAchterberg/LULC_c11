library(terra) 
library(sf)  

library(tidyverse)
library(tidyr)  
library(dplyr)  
library(ggplot2)  
library(landscapemetrics)

library(raster)
library(scales)

getwd()
setwd("/home/verena/Documents/Project/WorkSpace/Data/Municipalities")
setwd("/home/verena/Documents/Project/WorkSpace/Results")

#load data
municipality_shp <- st_read("IBGEmun_clipped_LULCMB_v3.shp")
forest_by_year_ha_wide_40 <- read_xlsx("Script3_forest_municipality_ha_wide_40.xlsx") #loss in ha

#join by CD_MUN
municipality_shp$CD_MUN <- as.character(municipality_shp$CD_MUN)
forest_by_year_ha_wide_40$CD_MUN <- as.character(forest_by_year_ha_wide_40$CD_MUN)

ForestCover_CD_MUN <- municipality_shp %>%
  left_join(forest_by_year_ha_wide_40, by = "CD_MUN")

#have municipality size in ha (like forest cover) instead of m
crs(ForestCover_CD_MUN)
ForestCover_CD_MUN <- st_transform(ForestCover_CD_MUN, 5880)

ForestCover_CD_MUN$area_ha <- as.numeric(st_area(ForestCover_CD_MUN)) / 10000

print(ForestCover_CD_MUN)



## relative forest cover

    #for 1986

ForestCover_CD_MUN$forest1986_pct <-
  (ForestCover_CD_MUN$`1986` / ForestCover_CD_MUN$area_ha) * 100


ggplot(ForestCover_CD_MUN) +
  geom_sf(aes(fill = forest1986_pct),
          colour = NA) +
  scale_fill_gradient(
    low = "salmon",
    high = "darkgreen",
    name = "Forest cover (%)"
  ) +
  labs(
    title = "Relative Forest Cover (1986)"
  ) +
  theme_minimal()


    #for 2025

ForestCover_CD_MUN$forest2025_pct <-
  (ForestCover_CD_MUN$`2025` / ForestCover_CD_MUN$area_ha) * 100


ggplot(ForestCover_CD_MUN) +
  geom_sf(aes(fill = forest2025_pct),
          colour = NA) +
  scale_fill_gradient(
    low = "salmon",
    high = "darkgreen",
    name = "Forest cover (%)"
  ) +
  labs(
    title = "Relative Forest Cover (2025)"
  ) +
  theme_minimal()


##compare 2025 to 1986

      #percentage point gain
ForestCover_CD_MUN$change_pct25_86 <-
  ForestCover_CD_MUN$forest2025_pct -
  ForestCover_CD_MUN$forest1986_pct

ggplot(ForestCover_CD_MUN) +
  geom_sf(aes(fill = change_pct25_86),
          colour = NA) +
  scale_fill_gradient2(
    low = "red",
    mid = "white",
    high = "darkgreen",
    midpoint = 0,
    name = "Change (%)"
  ) +
  labs(
    title = "Change in Relative Forest Cover (1986-2025)"
  ) +
  theme_minimal() +
  theme(
    panel.background = element_rect(fill = "grey85", colour = NA),
    plot.background = element_rect(fill = "grey85", colour = NA)
  )

ForestCover_CD_MUN  #new table with all information that can be used going forward

getwd()
setwd("/home/verena/Documents/Project/WorkSpace/Data/Municipalities")
setwd("/home/verena/Documents/Project/WorkSpace/Results")

#save
write_xlsx(st_drop_geometry(ForestCover_CD_MUN),
           "Script6_forest_municipality_ha_wide_40.xlsx")



