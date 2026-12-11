library(terra) 
library(sf)  

library(tidyverse)
library(tidyr)  
library(dplyr)  
library(ggplot2)  
library(landscapemetrics)

library(raster)
library(scales)
library(writexl)
library(readxl)

getwd()
setwd("/home/verena/Documents/Project/WorkSpace/Results")

##everything looking at 41 years (1985-2025) and ha
forest_by_year_ha_wide <- read_xlsx("Script3_forest_municipality_ha_wide.xlsx")
head(forest_by_year_ha_wide)
nrow(forest_by_year_ha_wide)

#remove 1985 and 1986
forest_by_year_ha_wide_39 <- forest_by_year_ha_wide[, !names(forest_by_year_ha_wide) %in% c("1985", "1986")]
head(forest_by_year_ha_wide_39) #check results

## 1) Filter municipalities with forest loss between 1987 and 2001

# Keep only rows where 2001 < 1987
Forest_2001sm1987_filtered_ha <- forest_by_year_ha_wide_39[forest_by_year_ha_wide_39$'2001' < forest_by_year_ha_wide_39$'1987', ]

nrow(Forest_2001sm1987_filtered_ha)


# could save but don't think I will use this again (?)
#write_xlsx(Forest_2001sm1987_filtered_ha, "Script4_b_mun_ForestLoss1987_2001.xlsx")


##plot this:
years_1987to2015 <- paste0(1987:2015)

#sum columns
Forest_2001sm1987_filtered_ha_sum <- colSums(Forest_2001sm1987_filtered_ha[, years_1987to2015], na.rm = TRUE)

Forest_2001sm1987_filtered_ha_sum    # check output

#make dataframe
df_forest_2001sm1987_filtered_ha_sum <- data.frame(
  year = 1987:2015,
  forest_sum = as.numeric(Forest_2001sm1987_filtered_ha_sum)
)

#plot (only municipalities experiencing loss between 1986 and 2001)
ggplot(df_forest_2001sm1987_filtered_ha_sum,
       aes(x = year, y = forest_sum)) +
  geom_line() +
  geom_point() +
  labs(
    title = "Municipalities with loss between 1985 and 2001",
    x = "Year",
    y = "Forest Cover (mha)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  geom_vline(xintercept = 2001, color = "deeppink") +
  geom_vline(xintercept = 2015, color = "lightsalmon") +
  scale_y_continuous(
    labels = function(x) x / 1e6) +
  scale_x_continuous(breaks = seq(min(df_forest_2001sm1987_filtered_ha_sum$year), max(df_forest_2001sm1987_filtered_ha_sum$year), by = 1))


## 2) split 2001 to 2015 into increase and decrease

Forest_2001sm1987_filtered_ha

#only keep years 1986 to 2015
Loss1987to2001_2015analysis <- Forest_2001sm1987_filtered_ha[
  ,
  c("CD_MUN", paste0(1987:2015))
]

head(Loss1987to2001_2015analysis)

Loss2001to2015_b <- Loss1987to2001_2015analysis[Loss1987to2001_2015analysis$'2001' > Loss1987to2001_2015analysis$'2015', ]
Gain2001to2015_b <- Loss1987to2001_2015analysis[Loss1987to2001_2015analysis$'2001' < Loss1987to2001_2015analysis$'2015', ]

nrow(Loss2001to2015_b)
nrow(Gain2001to2015_b)
nrow(Loss1987to2001_2015analysis)

#sum ha values
years_1987to2015 <- paste0(1987:2015)

Loss2001to2015_b_sum <- colSums(Loss2001to2015_b[, years_1987to2015], na.rm = TRUE)
Gain2001to2015_b_sum <- colSums(Gain2001to2015_b[, years_1987to2015], na.rm = TRUE)

df_plot_2001to2015_b <- data.frame(
  year = rep(1987:2015, 2),
  forest_area = c(Loss2001to2015_b_sum, Gain2001to2015_b_sum),
  group = c(
    rep("Loss", length(Loss2001to2015_b_sum)),
    rep("Gain", length(Gain2001to2015_b_sum))
  )
)


ggplot(df_plot_2001to2015_b,
       aes(x = year, y = forest_area, color = group)) +
  geom_line(linewidth = 1) +
  labs(
    title = "Municipalities by Loss / Gain from 2001 - 2015",
    x = "Year",
    y = "Total forest area (mha)",
    color = "Group"
  ) +
  scale_color_manual(
    values = c("Loss" = "red",
               "Gain" = "darkgreen")
  ) +
  theme_minimal() +
  geom_vline(xintercept = 2001, color = "plum4", linewidth = 1) +
  scale_y_continuous(
    labels = function(x) x / 1e6) +
  scale_x_continuous(breaks = seq(min(df_plot_2001to2015_b$year), max(df_plot_2001to2015_b$year), by = 1)) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) 

