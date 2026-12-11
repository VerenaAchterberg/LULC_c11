library(terra) 
library(sf)  

library(tidyverse)
library(tidyr)  
library(dplyr)  
library(ggplot2)  
library(landscapemetrics)

library(raster)
library(scales)

#install.packages("ggalluvial")
library(ggalluvial)


getwd()
setwd("/home/verena/Documents/Project/WorkSpace/Data/Municipalities")
setwd("/home/verena/Documents/Project/WorkSpace/Results")

df_ForestCover_CD_MUN <- read_xlsx("Script6_forest_municipality_ha_wide_40.xlsx")

print(df_ForestCover_CD_MUN)

## 13%

df_ForestCover_CD_MUN_change <- df_ForestCover_CD_MUN %>%      #case_when() looks at one after another, abs() includes positive and negative
  mutate(
    change_1986_1995 = `1995` - `1986`,
    category_1986_1995 = case_when(
      abs(change_1986_1995) <= 0.13 * area_ha ~ "No change",
      change_1986_1995 > 0 ~ "Positive",
      TRUE ~ "Negative"
    ),
    
    change_1996_2005 = `2005` - `1996`,
    category_1996_2005 = case_when(
      abs(change_1996_2005) <= 0.13 * area_ha ~ "No change",
      change_1996_2005 > 0 ~ "Positive",
      TRUE ~ "Negative"
    ),
    
    change_2006_2015 = `2015` - `2006`,
    category_2006_2015 = case_when(
      abs(change_2006_2015) <= 0.13 * area_ha ~ "No change",
      change_2006_2015 > 0 ~ "Positive",
      TRUE ~ "Negative"
    ),
    
    change_2016_2025 = `2025` - `2016`,
    category_2016_2025 = case_when(
      abs(change_2016_2025) <= 0.13 * area_ha ~ "No change",
      change_2016_2025 > 0 ~ "Positive",
      TRUE ~ "Negative"
    )
  )


#check results
table(df_ForestCover_CD_MUN_change$category_1986_1995)

table(df_ForestCover_CD_MUN_change$category_1996_2005)

table(df_ForestCover_CD_MUN_change$category_2006_2015)

table(df_ForestCover_CD_MUN_change$category_2016_2025)

#all together
df_ForestCover_CD_MUN_change %>%
  select(starts_with("category")) %>%
  pivot_longer(
    everything(),
    names_to = "decade",
    values_to = "category"
  ) %>%
  count(decade, category)

write_xlsx(df_ForestCover_CD_MUN_change,
           "Script7_DecadeChange_13.xlsx")

## sankey diagram

library(dplyr)
library(tidyr)

sankey_data <- df_ForestCover_CD_MUN_change %>%
  dplyr::select(
    category_1986_1995,
    category_1996_2005,
    category_2006_2015,
    category_2016_2025
  )

sankey_counts <- sankey_data %>%
  count(
    category_1986_1995,
    category_1996_2005,
    category_2006_2015,
    category_2016_2025
  )


ggplot(
  sankey_counts,
  aes(
    axis1 = category_1986_1995,
    axis2 = category_1996_2005,
    axis3 = category_2006_2015,
    axis4 = category_2016_2025,
    y = n
  )
) +
  geom_alluvium(aes(fill = category_1986_1995), width = 0.15) +
  geom_stratum(aes(fill = after_stat(stratum)), width = 0.2) +
  geom_text(
    stat = "stratum",
    aes(label = paste(after_stat(stratum), "\n(n=", after_stat(count), ")"))
  ) +
  scale_fill_manual(
    values = c(
      "Positive" = "forestgreen",
      "Negative" = "firebrick",
      "No change" = "grey70"
    )
  ) +
  scale_x_discrete(
    limits = c("1986-1995", "1996-2005", "2006-2015", "2016-2025")
  ) +
  labs(
    x = "Decade",
    y = "Number of municipalities",
    fill = "Category"
  ) +
  theme_minimal()


## 7% ---------------------------------

df_ForestCover_CD_MUN_change_7 <- df_ForestCover_CD_MUN %>%      #case_when() looks at one after another, abs() includes positive and negative
  mutate(
    change_1986_1995 = `1995` - `1986`,
    category_1986_1995 = case_when(
      abs(change_1986_1995) <= 0.07 * area_ha ~ "No change",
      change_1986_1995 > 0 ~ "Positive",
      TRUE ~ "Negative"
    ),
    
    change_1996_2005 = `2005` - `1996`,
    category_1996_2005 = case_when(
      abs(change_1996_2005) <= 0.07 * area_ha ~ "No change",
      change_1996_2005 > 0 ~ "Positive",
      TRUE ~ "Negative"
    ),
    
    change_2006_2015 = `2015` - `2006`,
    category_2006_2015 = case_when(
      abs(change_2006_2015) <= 0.07 * area_ha ~ "No change",
      change_2006_2015 > 0 ~ "Positive",
      TRUE ~ "Negative"
    ),
    
    change_2016_2025 = `2025` - `2016`,
    category_2016_2025 = case_when(
      abs(change_2016_2025) <= 0.07 * area_ha ~ "No change",
      change_2016_2025 > 0 ~ "Positive",
      TRUE ~ "Negative"
    )
  )


#check results
table(df_ForestCover_CD_MUN_change_7$category_1986_1995)

table(df_ForestCover_CD_MUN_change_7$category_1996_2005)

table(df_ForestCover_CD_MUN_change_7$category_2006_2015)

table(df_ForestCover_CD_MUN_change_7$category_2016_2025)

#all together
df_ForestCover_CD_MUN_change_7 %>%
  dplyr::select(starts_with("category")) %>%
  pivot_longer(
    everything(),
    names_to = "decade",
    values_to = "category"
  ) %>%
  count(decade, category)

write_xlsx(df_ForestCover_CD_MUN_change_7,
           "Script7_DecadeChange_7.xlsx")

## sankey diagram

library(dplyr)
library(tidyr)

sankey_data_7 <- df_ForestCover_CD_MUN_change_7 %>%
  dplyr::select(
    category_1986_1995,
    category_1996_2005,
    category_2006_2015,
    category_2016_2025
  )

sankey_counts_7 <- sankey_data_7 %>%
  count(
    category_1986_1995,
    category_1996_2005,
    category_2006_2015,
    category_2016_2025
  )


ggplot(
  sankey_counts_7 ,
  aes(
    axis1 = category_1986_1995,
    axis2 = category_1996_2005,
    axis3 = category_2006_2015,
    axis4 = category_2016_2025,
    y = n
  )
) +
  geom_alluvium(aes(fill = category_1986_1995), width = 0.15) +
  geom_stratum(aes(fill = after_stat(stratum)), width = 0.2) +
  geom_text(
    stat = "stratum",
    aes(label = paste(after_stat(stratum), "\n(n=", after_stat(count), ")"))
  ) +
  scale_fill_manual(
    values = c(
      "Positive" = "forestgreen",
      "Negative" = "firebrick",
      "No change" = "grey70"
    )
  ) +
  scale_x_discrete(
    limits = c("1986-1995", "1996-2005", "2006-2015", "2016-2025")
  ) +
  labs(
    x = "Decade",
    y = "Number of municipalities",
    fill = "Category"
  ) +
  theme_minimal()


## check if sum of all municipalities change vs AF size is within threshold or not

total_forest <- df_ForestCover_CD_MUN %>%
  summarise(across(`1986`:`2025`, sum, na.rm = TRUE))

total_area <- sum(df_ForestCover_CD_MUN$area_ha, na.rm = TRUE)

total_change <- data.frame(
  decade = c("1986-1995", "1996-2005", "2006-2015", "2016-2025"),
  change_ha = c(
    total_forest$`1995` - total_forest$`1986`,
    total_forest$`2005` - total_forest$`1996`,
    total_forest$`2015` - total_forest$`2006`,
    total_forest$`2025` - total_forest$`2016`
  )
)


threshold_7 <- 0.07 * total_area

total_change_7 <- total_change %>%
  mutate(
    category_7 = case_when(
      abs(change_ha) <= threshold_7 ~ "No change",
      change_ha > threshold_7 ~ "Positive",
      change_ha < -threshold_7 ~ "Negative"
    )
  )


threshold_13 <- 0.13 * total_area

total_change_13 <- total_change %>%
  mutate(
    category_13 = case_when(
      abs(change_ha) <= threshold_13 ~ "No change",
      change_ha > threshold_13 ~ "Positive",
      change_ha < -threshold_13 ~ "Negative"
    )
  )


total_change_summary <- total_change %>%
  mutate(
    category_7 = case_when(
      abs(change_ha) <= 0.07 * total_area ~ "No change",
      change_ha > 0.07 * total_area ~ "Positive",
      TRUE ~ "Negative"
    ),
    category_13 = case_when(
      abs(change_ha) <= 0.13 * total_area ~ "No change",
      change_ha > 0.13 * total_area ~ "Positive",
      TRUE ~ "Negative"
    )
  )

total_change_summary











