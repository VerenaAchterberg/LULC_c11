library(terra) 
library(sf)  

library(tidyverse)
library(tidyr)  
library(dplyr)  
library(ggplot2)  
library(landscapemetrics)

library(raster)
library(scales)

##How much is forest cover in each municipality increasing / decreasing?

##things from other scripts that I might need:

#Loss2001to2015 <- Loss1987to2001_filtered[Loss1987to2001_filtered$'2001' > Loss1987to2001_filtered$'2015', ]
#Gain2001to2015 <- Loss1987to2001_filtered[Loss1987to2001_filtered$'2001' < Loss1987to2001_filtered$'2015', ]
#AFmunicipalities_v3 <- st_read("AFmunicipalities_v3.shp")

#from Script 4:
#Loss1987to2001 <- read.csv("Results_Tables/ForestLoss1987_2001_new.csv", check.names = FALSE)
#Loss1987to2001_filtered <- Loss1987to2001[,c("CD_MUN", paste0(1987:2015))]

Loss2001to2015 <- read_excel("ResultsTable/Loss2001to2015.csv")
Gain2001to2015 <- read_excel("ResultsTable/Gain2001to2015.csv")

Loss2001to2015 #split tables
Gain2001to2015
AFmunicipalities_v3
Loss1987to2001 ## all mun with loss between 1987-2001 (1987-2024)
Loss1987to2001_filtered ## all mun with loss between 1987-2001 (1987-2015)

##st_write(Gain2001to2015, "Results_Tables/Gain2001to2015.csv")

##-------------

crs(AFmunicipalities_v3) #make sure everything is in meters

AFmunicipalities_v3$area_m2 <- st_area(AFmunicipalities_v3)

AFmunicipalities_v3$all_pixels <- as.numeric(AFmunicipalities_v3$area_m2) / (30 * 30)

AFmunicipalities_v3$area_ha <- as.numeric(AFmunicipalities_v3$area_m2) / 10000

head(AFmunicipalities_v3)

ForestCover_until2015 <- Loss1987to2001_filtered
ForestCover_until2024 <- Loss1987to2001

AFmunicipalities_v3$CD_MUN <- as.character(AFmunicipalities_v3$CD_MUN)
ForestCover_until2024$CD_MUN <- as.character(ForestCover_until2015$CD_MUN)

AFmunicipalities_v3 <- AFmunicipalities_v3 %>%
  left_join(ForestCover_until2024, by = "CD_MUN")

AFmunicipalities_v3 <- AFmunicipalities_v3 %>%    ##2001 %
  mutate(
    FCperc_2001 = `2001`/area_ha * 100
  )

ggplot(AFmunicipalities_v3) +
  geom_sf(aes(fill = FCperc_2001), color = NA) +
  scale_fill_gradient2(
    mid = "salmon",
    high = "darkgreen",
    midpoint = 0,
    name = "Cover (%)"
  ) +
  theme_minimal() +
  labs(
    title = "Forest Cover per Municipality 2001")

          #------------

AFmunicipalities_v3 <- AFmunicipalities_v3 %>%    ##2015 %
  mutate(
    FCperc_2015 = `2015`/area_ha * 100
  )

ggplot(AFmunicipalities_v3) +
  geom_sf(aes(fill = FCperc_2015), color = NA) +
  scale_fill_gradient2(
    mid = "salmon",
    high = "darkgreen",
    midpoint = 0,
    name = "Cover (%)"
  ) +
  theme_minimal() +
  labs(
    title = "Forest Cover per Municipality 2015")

        ##-----------------

AFmunicipalities_v3 <- AFmunicipalities_v3 %>%    ##2024 %
  mutate(
    FCperc_2024 = `2024`/area_ha * 100
  )

ggplot(AFmunicipalities_v3) +
  geom_sf(aes(fill = FCperc_2024), color = NA) +
  scale_fill_gradient2(
    mid = "salmon",
    high = "darkgreen",
    midpoint = 0,
    name = "Cover (%)"
  ) +
  theme_minimal() +
  labs(
    title = "Forest Cover per Municipality 2024")

## How many pixels/municipality are changing between 2001-2015 or 2001-2024?

    ## 2001 - 2015

AFmunicipalities_v3 <- AFmunicipalities_v3 %>%
  mutate(
    FCchange2001_2015 = (`2015` - `2001`)/area_ha * 100
  )

ggplot(AFmunicipalities_v3) +
  geom_sf(aes(fill = FCchange2001_2015), color = NA) +
  scale_fill_gradient2(
    low = "darkred",
    mid = "white",
    high = "darkgreen",
    midpoint = 0,
    name = "Change in Cover (%)"
  ) +
  theme_minimal() +
  labs(
    title = "Change 2001 - 2015")


    ## 2001 - 2024

AFmunicipalities_v3 <- AFmunicipalities_v3 %>%
  mutate(
    FCchange2001_2024 = (`2024` - `2001`)/area_ha * 100
  )

ggplot(AFmunicipalities_v3) +
  geom_sf(aes(fill = FCchange2001_2024), color = NA) +
  scale_fill_gradient2(
    low = "darkred",
    mid = "white",
    high = "darkgreen",
    midpoint = 0,
    name = "Change in Cover (%)"
  ) +
  theme_minimal() +
  labs(
    title = "Change 2001 - 2024")



colours() "salmon"
help(scale_fill_gradient2)

#AFmunicipalities_v3$CD_MUN <- as.character(AFmunicipalities_v3$CD_MUN)

#AFmunicipalities_v3$CD_MUN <- as.character(AFmunicipalities_v3$CD_MUN)
#ForestCover_until2024$CD_MUN <- as.character(ForestCover_until2015$CD_MUN)


AFmunicipalities_v3 <- AFmunicipalities_v3 %>%        ##2015
  mutate(
    FCchange2015 = (`2015` - `2001`)/`2001` * 100
  )

ggplot(AFmunicipalities_v3) +
  geom_sf(aes(fill = FCchange2015), color = NA) +
  scale_fill_gradient2(
    low = "darkred",
    mid = "white",
    high = "darkgreen",
    midpoint = 0,
    name = "Change in Cover (%)"
  ) +
  theme_minimal() +
  labs(
    title = "Change in Forest Cover compared to 2001 (2015)")

##---------------

AFmunicipalities_v3 <- AFmunicipalities_v3 %>%        ##2024
  mutate(
    FCchange2024 = (`2024` - `2001`)/`2001` * 100
  )

ggplot(AFmunicipalities_v3) +
  geom_sf(aes(fill = FCchange2024), color = NA) +
  scale_fill_gradient2(
    low = "darkred",
    mid = "white",
    high = "darkgreen",
    midpoint = 0,
    name = "Change in Cover (%)"
  ) +
  theme_minimal() +
  labs(
    title = "Change in Forest Cover compared to 2001 (2024)")




#option if I want to save images rather than always loading them
p <- ggplot.....
ggsave(p, "p.pdf")
