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

getwd()
setwd("/home/verena/Documents/Project/WorkSpace/Data/Municipalities")

muni <- st_read("BR_Municipios_2025/BR_Municipios_2025.shp")
biome <- st_read("raster_footprint_clipped.shp")
biome_big <- st_read("raster_footprint_clipped_big.shp")

st_crs(muni)
st_crs(biome) #don't actually need this
st_crs(biome_big)

biome_big <- st_transform(biome_big, st_crs(muni))
same.crs(biome_big, muni)
plot(st_geometry(biome_big))

#municipalities fully within

muni_within <- muni[st_within(muni, biome_big, sparse = FALSE), ]
plot(st_geometry(muni_within))

setwd("/home/verena/Documents/Project/WorkSpace/Results")
st_write(muni_within, "Script5_municipalities_withinAF.shp")

  #get list of municipality codes
CD_MUN_within <- muni_within$CD_MUN
print(CD_MUN_within)

  #save
write_xlsx(data.frame(CD_MUN_within),
          "Script5_municipalities_withinAF.xlsx")


###municipalities cut by border

intersecting <- muni[st_intersects(muni, biome_big, sparse = FALSE), ]

split_muni <- intersecting[!st_within(intersecting,
                                      biome_big,
                                      sparse = FALSE), ]

CD_MUN_split <- split_muni$CD_MUN
print(CD_MUN_split)

#save
write_xlsx(data.frame(CD_MUN_split),
           "Script5_municipalities_splitAF.xlsx")


nrow(data.frame(CD_MUN_within)) #2,356
nrow(data.frame(CD_MUN_split)) #671




#calculate forest loss for both groups, 1)within and 2)split

forest_by_year_ha_wide_40 <- read_xlsx("Script3_forest_municipality_ha_wide_40.xlsx") #loss in ha

  #within
loss_within <- forest_by_year_ha_wide_40 %>%
  filter(CD_MUN %in% CD_MUN_within)
print(loss_within)

annual_loss_within <- loss_within %>%
  summarise(across(-CD_MUN, sum, na.rm = TRUE))
print(annual_loss_within)

annual_loss_within_long <- annual_loss_within %>%
  pivot_longer(
    cols = everything(),
    names_to = "year",
    values_to = "forest_by_year_ha_wide_40"
  )
print(annual_loss_within_long)


  #split
loss_split <- forest_by_year_ha_wide_40 %>%
  filter(CD_MUN %in% CD_MUN_split)
print(loss_split)

annual_loss_split <- loss_split %>%
  summarise(across(-CD_MUN, sum, na.rm = TRUE))
print(annual_loss_split)

annual_loss_split_long <- annual_loss_split %>%
  pivot_longer(
    cols = everything(),
    names_to = "year",
    values_to = "forest_by_year_ha_wide_40"
  )
print(annual_loss_split_long)




#plot both together

annual_loss_within_long$group <- "Fully within biome"
annual_loss_split_long$group <- "Split by border"

comparison_mun <- bind_rows(
  annual_loss_within_long,
  annual_loss_split_long
)
print(comparison_mun)


comparison_mun$year <- as.numeric(comparison_mun$year)

ggplot(comparison_mun,
       aes(x = year,
           y = forest_by_year_ha_wide_40,
           color = group)) +
  geom_line(linewidth = 0.8) +
  geom_point() +
  labs(
    x = "Year",
    y = "Forest loss (ha)",
    color = NULL
  ) +
  theme_minimal() +
  theme_minimal() +
  geom_vline(xintercept = 2001, color = "deeppink") +
  geom_vline(xintercept = 2015, color = "lightsalmon") +
  scale_x_continuous(breaks = seq(min(comparison_mun$year), max(comparison_mun$year), by = 1)) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  scale_y_continuous(labels = comma)



#plot both separately 

  #fully within

annual_loss_within_long$year <- as.numeric(annual_loss_within_long$year)

ggplot(annual_loss_within_long, aes(x = year, y = forest_by_year_ha_wide_40)) +
  geom_line(linewidth = 0.5) +
  geom_point() +
  labs(
    x = "Year",
    y = "Forest Loss (Mha)"
  ) +
  theme_minimal() +
  scale_x_continuous(breaks = seq(min(annual_loss_within_long$year), max(annual_loss_within_long$year), by = 1)) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  scale_y_continuous(labels = comma) +
  scale_y_continuous(
    labels = function(x) x / 1e6
  )


  #split

annual_loss_split_long$year <- as.numeric(annual_loss_split_long$year)

ggplot(annual_loss_split_long, aes(x = year, y = forest_by_year_ha_wide_40)) +
  geom_line(linewidth = 0.5) +
  geom_point() +
  labs(
    x = "Year",
    y = "Forest Loss (Mha)"
  ) +
  theme_minimal() +
  scale_x_continuous(breaks = seq(min(annual_loss_split_long$year), max(annual_loss_split_long$year), by = 1)) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  scale_y_continuous(labels = comma) +
  scale_y_continuous(
    labels = function(x) x / 1e6)



##do I want to redo this and look only at municipalities experiencing loss between 1986 and 2001?


