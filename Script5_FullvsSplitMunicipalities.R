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
setwd()

muni <- st_read("BR_Municipios_2025/BR_Municipios_2025.shp")
biome <- st_read("raster_footprint_clipped.shp")

st_crs(muni)
st_crs(biome)

biome <- st_transform(biome, st_crs(muni))

#municipalities fully within

muni_within <- muni[st_within(muni, biome, sparse = FALSE), ]
plot(st_geometry(muni_within))

setwd("/home/verena/Documents/Project/WorkSpace/Results")
st_write(muni_within, "Script5_municipalities_withinAF.shp")

  #get list of municipality codes
CD_MUN_within <- muni_within$CD_MUN
print(CD_MUN_within)

  #save
write_xlsx(data.frame(CD_MUN_within),
          "Script_5_municipalities_withinAF.xlsx")


###municipalities cut by border

intersecting <- muni[st_intersects(muni, biome, sparse = FALSE), ]

split_muni <- intersecting[!st_within(intersecting,
                                      biome,
                                      sparse = FALSE), ]

CD_MUN_split <- split_muni$CD_MUN
print(CD_MUN_split)

#save
write_xlsx(data.frame(CD_MUN_split),
           "Script_5_municipalities_splitAF.xlsx")


nrow(data.frame(CD_MUN_within)) #2,196
nrow(data.frame(CD_MUN_split)) #831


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
    title = "Forest Loss Full Municipalities",
    x = "Year",
    y = "Forest Loss (ha)"
  ) +
  theme_minimal() +
  geom_vline(xintercept = 2001, color = "deeppink") +
  geom_vline(xintercept = 2015, color = "lightsalmon") +
  scale_x_continuous(breaks = seq(min(annual_loss_within_long$year), max(annual_loss_within_long$year), by = 1)) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  scale_y_continuous(labels = comma)


  #split

annual_loss_split_long$year <- as.numeric(annual_loss_split_long$year)

ggplot(annual_loss_split_long, aes(x = year, y = forest_by_year_ha_wide_40)) +
  geom_line(linewidth = 0.5) +
  geom_point() +
  labs(
    title = "Forest Loss Split Municipalities",
    x = "Year",
    y = "Forest Loss (ha)"
  ) +
  theme_minimal() +
  geom_vline(xintercept = 2001, color = "deeppink") +
  geom_vline(xintercept = 2015, color = "lightsalmon") +
  scale_x_continuous(breaks = seq(min(annual_loss_split_long$year), max(annual_loss_split_long$year), by = 1)) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  scale_y_continuous(labels = comma)


##----------------
##faster??
library(readxl)

getwd()

municipalities_full_new <- vect("OnlyFullMunicipalities/AFmunicipalities_v6.shp")
forest_wide <- read.csv("forest_area_by_municipality_wide_new_pixel.csv")

valid_ids <- municipalities_full_new$CD_MUN

forestloss_fullmun <- forest_wide %>%
  filter(CD_MUN %in% valid_ids)

nrow(forest_wide) ##3,082
nrow(forestloss_fullmun) ##2,340

##write.csv(forestloss_fullmun, "ForestLoss_FullMunicipalities.csv")

forestloss_fullmun

annual_loss <- colSums(
  forestloss_fullmun[, -1],
  na.rm = TRUE
)

annual_loss

annualloss_fullmun_df <- data.frame(
  year = as.numeric(gsub("X", "", names(annual_loss))),
  total_loss = as.numeric(annual_loss)
)

ggplot(annualloss_fullmun_df, aes(x = year, y = total_loss)) +
  geom_line(linewidth = 0.5) +
  geom_point() +
  labs(
  title = "Forest Loss Full Municipalities",
  x = "Year",
  y = "Forest Loss (pixels)"
  ) +
  theme_minimal() +
  geom_vline(xintercept = 2001, color = "deeppink") +
  geom_vline(xintercept = 2015, color = "lightsalmon") +
  scale_x_continuous(breaks = seq(min(forest_counts$year), max(forest_counts$year), by = 1)) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  scale_y_continuous(labels = comma)

##in mha
ggplot(annualloss_fullmun_df, aes(x = year, y = total_loss)) +
  geom_line(linewidth = 0.5) +
  geom_point() +
  labs(
    title = "Forest Loss Full Municipalities",
    x = "Year",
    y = "Forest Loss (Mha)"
  ) +
  theme_minimal() +
  geom_vline(xintercept = 2001, color = "deeppink") +
  geom_vline(xintercept = 2015, color = "lightsalmon") +
  scale_x_continuous(breaks = seq(min(forest_counts$year), max(forest_counts$year), by = 1)) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  scale_y_continuous(labels = comma) +
  scale_y_continuous(
  labels = function(x) round(x * 0.09/1e6, 1)
)



##------not the municipalities that are split


municipalities_full_new <- vect("OnlyFullMunicipalities/AFmunicipalities_v6.shp")
forest_wide <- read.csv("forest_area_by_municipality_wide_new_pixel.csv")

valid_ids <- municipalities_full_new$CD_MUN

forestloss_splitmun <- forest_wide %>%
  filter(!CD_MUN %in% valid_ids)

write.csv(forestloss_splitmun, "forestloss_splitmun.csv")

nrow(forest_wide) ##3,082
nrow(forestloss_fullmun) ##2,340
nrow(forestloss_splitmun) ##742

##-----

forestloss_splitmun 

annual_loss_split <- colSums(
  forestloss_splitmun[, -1],
  na.rm = TRUE
)

annual_loss_split

annualloss_split_df <- data.frame(
  year = as.numeric(gsub("X", "", names(annual_loss_split))),
  total_loss = as.numeric(annual_loss_split)
)


ggplot(annualloss_split_df, aes(x = year, y = total_loss)) +
  geom_line(linewidth = 0.5) +
  geom_point() +
  labs(
    title = "Total Forest Loss per Year",
    x = "Year",
    y = "Forest Loss (pixels)"
  ) +
  theme_minimal() +
  geom_vline(xintercept = 2001, color = "deeppink") +
  geom_vline(xintercept = 2015, color = "lightsalmon") +
  scale_x_continuous(breaks = seq(min(forest_counts$year), max(forest_counts$year), by = 1)) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  scale_y_continuous(labels = comma)


##in mha
ggplot(annualloss_split_df, aes(x = year, y = total_loss)) +
  geom_line(linewidth = 0.5) +
  geom_point() +
  labs(
    title = "Forest Loss Split Municipalities",
    x = "Year",
    y = "Forest Loss (Mha)"
  ) +
  theme_minimal() +
  geom_vline(xintercept = 2001, color = "deeppink") +
  geom_vline(xintercept = 2015, color = "lightsalmon") +
  scale_x_continuous(breaks = seq(min(forest_counts$year), max(forest_counts$year), by = 1)) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  scale_y_continuous(
    labels = function(x) round(x * 0.09/1e6, 1)
  )

##plot both together

# Municipalities in shapefile

year_1987to2024
year_1987to2024 <- paste0("X", year_1987to2024)

annual_in <- colSums(
  forestloss_fullmun[, year_1987to2024],
  na.rm = TRUE
)

annual_in_df <- data.frame(
  year = as.numeric(gsub("X", "", names(annual_in))),
  loss_mha = as.numeric(annual_in) * 0.09 / 1e6,
  group = "Fully in"
)

# Municipalities NOT in shapefile
annual_out <- colSums(
  forestloss_splitmun[, yeyear_1987to2024ar_cols],
  na.rm = TRUE)

annual_out_df <- data.frame(
  year = as.numeric(gsub("X", "", names(annual_out))),
  loss_mha = as.numeric(annual_out) * 0.09 / 1e6,
  group = "Split"
)


comparison_df <- rbind(annual_in_df, annual_out_df)

ggplot(comparison_df,
       aes(x = year,
           y = loss_mha,
           colour = group)) +
  geom_line(linewidth = 1) +
  geom_point(size = 1) +
  labs(
  x = "Year",
  y = "Forest loss (Mha)",
  colour = "Municipality group"
  ) +
  theme_minimal() +
  geom_vline(xintercept = 2001, color = "deeppink") +
  geom_vline(xintercept = 2015, color = "lightsalmon") +
  scale_x_continuous(breaks = seq(min(comparison_df$year), max(comparison_df$year), by = 1)) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))



##-------------------
##redo with only municipalities that experience loss between 1987 and 2001

ALL_Loss1987to2001_list <- read_excel("Results_Tables/CD_MUN_Loss1987_2001.xlsx")
ForestLoss_FullMunicipalities_all <- read_excel("ForestLoss_FullMunicipalities.xlsx")


# Keep only municipalities that are in the first file
ForestLoss_FullMun_1987_2001 <- ForestLoss_FullMunicipalities_all %>%
  filter(CD_MUN %in% ALL_Loss1987to2001_list$CD_MUN)

write.csv(ForestLoss_FullMun_1987_2001, "ForestLoss_FullMun_1987_2001.csv")

    ##same for split municipalities
ForestLoss_SplitMunicipalities_all <- read_excel("forestloss_splitmun.xlsx")

ForestLoss_SplitMun_1987_2001 <- ForestLoss_SplitMunicipalities_all %>%
  filter(CD_MUN %in% ALL_Loss1987to2001_list$CD_MUN)

write.csv(ForestLoss_SplitMun_1987_2001, "ForestLoss_SplitMun_1987_2001.csv")

    ##plot

year_1987to2024
year_1987to2024 <- paste0("X", year_1987to2024)

  #remove X from names
names(ForestLoss_FullMun_1987_2001) <-
  sub("^X", "", names(ForestLoss_FullMun_1987_2001))

annual_in_1987_2001 <- colSums(
  ForestLoss_FullMun_1987_2001[, year_1987to2024],
  na.rm = TRUE
)

annual_in_1987_2001_df <- data.frame(
  year = as.numeric(gsub("X", "", names(annual_in_1987_2001))),
  loss_mha = as.numeric(annual_in_1987_2001) * 0.09 / 1e6,
  group = "Fully in"
)

# Municipalities NOT in shapefile

#remove X from names
names(ForestLoss_SplitMun_1987_2001) <-
  sub("^X", "", names(ForestLoss_SplitMun_1987_2001))

annual_out_1987_2001 <- colSums(
  ForestLoss_SplitMun_1987_2001[, year_1987to2024],
  na.rm = TRUE)

annual_out_1987_2001_df <- data.frame(
  year = as.numeric(gsub("X", "", names(annual_out_1987_2001))),
  loss_mha = as.numeric(annual_out_1987_2001) * 0.09 / 1e6,
  group = "Split"
)


in_out_1987_2001_df <- rbind(annual_in_1987_2001_df, annual_out_1987_2001_df)

ggplot(in_out_1987_2001_df,
       aes(x = year,
           y = loss_mha,
           colour = group)) +
  geom_line(linewidth = 1) +
  geom_point(size = 1) +
  labs(
    x = "Year",
    y = "Forest loss (Mha)",
    colour = "Municipality group"
  ) +
  theme_minimal() +
  geom_vline(xintercept = 2001, color = "deeppink") +
  geom_vline(xintercept = 2015, color = "lightsalmon") +
  scale_x_continuous(breaks = seq(min(in_out_1987_2001_df$year), max(in_out_1987_2001_df$year), by = 1)) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))
