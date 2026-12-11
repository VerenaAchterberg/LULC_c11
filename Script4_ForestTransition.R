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
##everthing looking at 40 years (1986-2025) and ha

forest_by_year_ha_wide_40 <- read_xlsx("Script3_forest_municipality_ha_wide_40.xlsx")
head(forest_by_year_ha_wide_40)
nrow(forest_by_year_ha_wide_40)

## 1) Filter municipalities with forest loss between 1986 and 2001

# Keep only rows where 2001 < 1985
Forest_2001sm1986_filtered_ha <- forest_by_year_ha_wide_40[forest_by_year_ha_wide_40$'2001' < forest_by_year_ha_wide_40$'1986', ]

nrow(Forest_2001sm1986_filtered_ha)

#used before to remove 1985 and 1986 but did 1985 removing earlier already this time
#FullTable_filtered <- FullTable_filtered[, !names(FullTable_filtered) %in% c("1985", "1986")]
#head(FullTable_filtered) check results

# Save
write_xlsx(
  Forest_2001sm1986_filtered_ha,
  "Script4_mun_ForestLoss1986_2001.xlsx"
  )


##plot this:
years_all <- paste0(1986:2025)
      
    #sum columns
Forest_2001sm1986_filtered_ha_sum <- colSums(Forest_2001sm1986_filtered_ha[, years_all], na.rm = TRUE)

Forest_2001sm1986_filtered_ha_sum    # check output

    #make dataframe
df_forest_2001sm1986_filtered_ha_sum <- data.frame(
  year = 1986:2025,
  forest_sum = as.numeric(Forest_2001sm1986_filtered_ha_sum)
)

    #plot (only municipalities experiencing loss between 1986 and 2001)
ggplot(df_forest_2001sm1986_filtered_ha_sum,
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
  scale_x_continuous(breaks = seq(min(df_forest_2001sm1986_filtered_ha_sum$year), max(df_forest_2001sm1986_filtered_ha_sum$year), by = 1))


## 2) split 2001 to 2015 into increase and decrease

Forest_2001sm1986_filtered_ha <- read_xlsx("Script4_mun_ForestLoss1986_2001.xlsx")

    #only keep years 1986 to 2015
Loss1986to2001_2015analysis <- Forest_2001sm1986_filtered_ha[
  ,
  c("CD_MUN", paste0(1986:2015))
]

head(Loss1986to2001_2015analysis)

Loss2001to2015 <- Loss1986to2001_2015analysis[Loss1986to2001_2015analysis$'2001' > Loss1986to2001_2015analysis$'2015', ]
Gain2001to2015 <- Loss1986to2001_2015analysis[Loss1986to2001_2015analysis$'2001' < Loss1986to2001_2015analysis$'2015', ]

nrow(Loss2001to2015)
nrow(Gain2001to2015)
nrow(Loss1986to2001_2015analysis)

  #sum ha values
year_1986to2015 <- paste0(1986:2015)

Loss2001to2015_sum <- colSums(Loss2001to2015[, year_1986to2015], na.rm = TRUE)
Gain2001to2015_sum <- colSums(Gain2001to2015[, year_1986to2015], na.rm = TRUE)

df_plot_2001to2015 <- data.frame(
  year = rep(1986:2015, 2),
  forest_area = c(Loss2001to2015_sum, Gain2001to2015_sum),
  group = c(
    rep("Loss", length(Loss2001to2015_sum)),
    rep("Gain", length(Gain2001to2015_sum))
  )
)


ggplot(df_plot_2001to2015,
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
  scale_x_continuous(breaks = seq(min(df_plot_2001to2015$year), max(df_plot_2001to2015$year), by = 1)) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) 



## 3) split 2001 to 2025 into increase and decrease

Loss1986to2001_2025analysis <- read_xlsx("Script4_mun_ForestLoss1986_2001.xlsx")
    ##is already 1986 to 2025, no filter necessary
head(Loss1986to2001_2025analysis)

Loss2001to2025 <- Loss1986to2001_2025analysis[Loss1986to2001_2025analysis$'2001' > Loss1986to2001_2025analysis$'2025', ]
Gain2001to2025 <- Loss1986to2001_2025analysis[Loss1986to2001_2025analysis$'2001' < Loss1986to2001_2025analysis$'2025', ]

nrow(Loss2001to2025)    #943
nrow(Gain2001to2025)    #1206
nrow(Loss1986to2001_2025analysis) #2151 (did missing two stay the same?)


year_1986to2025 <- paste0(1986:2025)

Loss2001to2025_sum <- colSums(Loss2001to2025[, year_1986to2025], na.rm = TRUE)
Gain2001to2025_sum <- colSums(Gain2001to2025[, year_1986to2025], na.rm = TRUE)

df_plot_2001to2025 <- data.frame(
  year = rep(1986:2025, 2),
  forest_area = c(Loss2001to2025_sum, Gain2001to2025_sum),
  group = c(
    rep("Loss", length(Loss2001to2025_sum)),
    rep("Gain", length(Gain2001to2025_sum))
  )
)


ggplot(df_plot_2001to2025,
       aes(x = year, y = forest_area, color = group)) +
  geom_line(linewidth = 1) +
  labs(
    x = "Year",
    y = "Total forest area (mha)",
    color = "Group"
  ) +
  scale_color_manual(
    values = c("Loss" = "red",
               "Gain" = "darkgreen")
  ) +
  theme_minimal() +
  geom_vline(xintercept = 2001, color = "slategrey", linewidth = 0.5) +
  scale_y_continuous(
    labels = function(x) x / 1e6) +
  scale_x_continuous(breaks = seq(min(df_plot_2001to2025$year), max(df_plot_2001to2025$year), by = 1)) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) 


##4) split into 2015>2001, 2025>2001 and rest

Forest_2001sm1986_filtered_ha <- read_xlsx("Script4_mun_ForestLoss1986_2001.xlsx")
nrow(Forest_2001sm1986_filtered_ha)

# Group 1
Group1 <- Forest_2001sm1986_filtered_ha[Forest_2001sm1986_filtered_ha$'2015' > Forest_2001sm1986_filtered_ha$'2001', ]

# Remaining municipalities
Remaining <- Forest_2001sm1986_filtered_ha[!(Forest_2001sm1986_filtered_ha$'2015' > Forest_2001sm1986_filtered_ha$'2001'), ]

# Group 2 (only among remaining)
Group2 <- Remaining[Remaining$'2025' > Remaining$'2001', ]

# Group 3 (everything left)
Group3 <- Remaining[!(Remaining$'2025' > Remaining$'2001'), ]

nrow(Group1)
nrow(Remaining)
nrow(Group2)
nrow(Group3)

year_1986to2025 <- paste0(1986:2025)

Group1_sum <- colSums(Group1[, year_1986to2025], na.rm = TRUE)
Group2_sum <- colSums(Group2[, year_1986to2025], na.rm = TRUE)
Group3_sum <- colSums(Group3[, year_1986to2025], na.rm = TRUE)

df_groups <- data.frame(
  year = 1986:2025,
  Group1 = as.numeric(Group1_sum),
  Group2 = as.numeric(Group2_sum),
  Group3 = as.numeric(Group3_sum)
)


plot_long <- rbind(
  data.frame(year = 1986:2025,
             forest = as.numeric(Group1_sum),
             group = "2015 > 2001"),
  data.frame(year = 1986:2025,
             forest = as.numeric(Group2_sum),
             group = "2025 > 2001"),
  data.frame(year = 1986:2025,
             forest = as.numeric(Group3_sum),
             group = "Remaining")
)

ggplot(plot_long,
       aes(x = year, y = forest, color = group)) +
  geom_line(linewidth = 1) +
  labs(
  x = "Year",
  y = "Total forest area (mha)",
  color = "Group") +
  theme_minimal() +
  geom_vline(xintercept = 2001, color = "violetred1", linewidth = 1) +
  geom_vline(xintercept = 2015, color = "violetred3", linewidth = 1) +
  scale_color_manual(
    values = c("2015 > 2001" = "darkgreen",
               "2025 > 2001" = "green",
               "Remaining" = "red")
  ) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  scale_y_continuous(
    labels = function(x) x / 1e6) +
  scale_x_continuous(breaks = seq(min(plot_long$year), max(plot_long$year), by = 1))

    ##just light green

df_Group2 <- data.frame(
  year = 1986:2025,
  Group2 = as.numeric(Group2_sum)
)

ggplot(df_Group2,
       aes(x = year, y = Group2, color = Group2)) +
  geom_line(linewidth = 1, color = "green") +
  labs(
    x = "Year",
    y = "Total forest area (mha)") +
  theme_minimal() +
  geom_vline(xintercept = 2001, color = "violetred1", linewidth = 1) +
  geom_vline(xintercept = 2015, color = "violetred3", linewidth = 1) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  scale_y_continuous(
    labels = function(x) x / 1e6) +
  scale_x_continuous(breaks = seq(min(df_Group2$year), max(df_Group2$year), by = 1))



##5) compare Loss and Gain tables from 2001-2015 and 2001-2024 and see how many municipalities move site

forest_by_year_ha_wide_40 <- read_xlsx("Script3_forest_municipality_ha_wide_40.xlsx")
head(forest_by_year_ha_wide_40)
nrow(forest_by_year_ha_wide_40)

Loss2001to2025 <- Loss1986to2001_2025analysis[Loss1986to2001_2025analysis$'2001' > Loss1986to2001_2025analysis$'2025', ]
Gain2001to2025 <- Loss1986to2001_2025analysis[Loss1986to2001_2025analysis$'2001' < Loss1986to2001_2025analysis$'2025', ]

Loss2001to2015 <- Loss1986to2001_2015analysis[Loss1986to2001_2015analysis$'2001' > Loss1986to2001_2015analysis$'2015', ]
Gain2001to2015 <- Loss1986to2001_2015analysis[Loss1986to2001_2015analysis$'2001' < Loss1986to2001_2015analysis$'2015', ]

status_2015 <- bind_rows(
  Loss2001to2015 %>% mutate(status_2015 = "loss"),
  Gain2001to2015 %>% mutate(status_2015 = "gain")
  ) %>%
  dplyr::select(CD_MUN, status_2015)     ##need to add dplyr:: because otherwise it tries to use different 'select'

status_2025 <- bind_rows(
  Loss2001to2025 %>% mutate(status_2025 = "loss"),
  Gain2001to2025 %>% mutate(status_2025 = "gain")
  ) %>%
  dplyr::select(CD_MUN, status_2025)

status_2015
status_2025

comparison <- full_join(
  status_2015,
  status_2025,
  by = "CD_MUN"
  )

  #head(comparison)

comparison %>%
  filter(status_2015 != status_2025)    #find where status has changed

comparison %>%
  filter(status_2015 == "gain",
       status_2025 == "loss") %>%
  nrow()


comparison %>%
  filter(status_2015 == "loss",
         status_2025 == "gain") %>%
  nrow()

table(comparison$status_2015,
      comparison$status_2025,
      useNA = "ifany")



##6)Map the above table

comparison_map <- comparison %>%
mutate(change = case_when(
  status_2015 == "gain" & status_2025 == "gain" ~ "Stayed gain",
  status_2015 == "loss" & status_2025 == "loss" ~ "Stayed loss",
  status_2015 == "gain" & status_2025 == "loss" ~ "Gain → Loss",
  status_2015 == "loss" & status_2025 == "gain" ~ "Loss → Gain",
  TRUE ~ NA_character_
))

comparison_map <- comparison_map %>%
  mutate(CD_MUN = as.character(CD_MUN))  #need to change before joining because one is character and one integer


## map these changes
setwd("/home/verena/Documents/Project/WorkSpace/Data/Municipalities")
AFmunicipalities_shp <- st_read("IBGEmun_clipped_LULCMB_v3.shp")
plot(st_geometry(AFmunicipalities_shp))

class(AFmunicipalities_shp$CD_MUN)
class(comparison_map$CD_MUN)


muni_comparison_map <- AFmunicipalities_shp %>%
  left_join(comparison_map, by = "CD_MUN")

ggplot(muni_comparison_map) +
geom_sf(aes(fill = change), colour = NA) +
scale_fill_manual(
  values = c(
    "Stayed gain" = "darkgreen",
    "Stayed loss" = "darkred",
    "Gain → Loss" = "lightcoral",
    "Loss → Gain" = "lightgreen"
  ),
  na.value = "grey90"
) +
labs(fill = "Forest cover change") +
theme_minimal()

st_write(muni_comparison_map, "/home/verena/Documents/Project/WorkSpace/Results/Script4_MuniComparison2015vs2024.shp")

##check coordinates
##try save and put in QGIS


colours()
