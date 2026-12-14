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
setwd("/home/verena/Documents/Project/WorkSpace/Results")

df_ForestCover_CD_MUN <- read_xlsx("Script6_forest_municipality_ha_wide_40.xlsx")

print(df_ForestCover_CD_MUN)

# same like scrip 7 but instead of comparing with municipality size, I am comparing with forest cover in first year of decade

      ## 13%

df_ForestCover_CD_MUN_change_b13 <- df_ForestCover_CD_MUN %>%
  mutate(
    change_1986_1995 = `1995` - `1986`,
    category_1986_1995 = case_when(
      abs(change_1986_1995) <= 0.13 * `1986` ~ "No change",
      change_1986_1995 > 0 ~ "Positive",
      TRUE ~ "Negative"
    ),
    
    change_1996_2005 = `2005` - `1996`,
    category_1996_2005 = case_when(
      abs(change_1996_2005) <= 0.13 * `1996` ~ "No change",
      change_1996_2005 > 0 ~ "Positive",
      TRUE ~ "Negative"
    ),
    
    change_2006_2015 = `2015` - `2006`,
    category_2006_2015 = case_when(
      abs(change_2006_2015) <= 0.13 * `2006` ~ "No change",
      change_2006_2015 > 0 ~ "Positive",
      TRUE ~ "Negative"
    ),
    
    change_2016_2025 = `2025` - `2016`,
    category_2016_2025 = case_when(
      abs(change_2016_2025) <= 0.13 * `2016` ~ "No change",
      change_2016_2025 > 0 ~ "Positive",
      TRUE ~ "Negative"
    )
  )



#check results
table(df_ForestCover_CD_MUN_change_b13$category_1986_1995)

table(df_ForestCover_CD_MUN_change_b13$category_1996_2005)

table(df_ForestCover_CD_MUN_change_b13$category_2006_2015)

table(df_ForestCover_CD_MUN_change_b13$category_2016_2025)

#all together
df_ForestCover_CD_MUN_change_b13 %>%
 dplyr::select(starts_with("category")) %>%
  pivot_longer(
    everything(),
    names_to = "decade",
    values_to = "category"
  ) %>%
  count(decade, category)

#write_xlsx(df_ForestCover_CD_MUN_change_b,     
          # "Script7_DecadeChange_13.xlsx")

## sankey diagram

sankey_data_b13 <- df_ForestCover_CD_MUN_change_b13 %>%
  dplyr::select(
    category_1986_1995,
    category_1996_2005,
    category_2006_2015,
    category_2016_2025
  )

sankey_counts_b13 <- sankey_data_b13 %>%
  count(
    category_1986_1995,
    category_1996_2005,
    category_2006_2015,
    category_2016_2025
  )


# Convert wide data to long format
sankey_long_b13 <- sankey_counts_b13 %>%
  mutate(id = row_number()) %>%
  to_lodes_form(
    axes = c(
      "category_1986_1995",
      "category_1996_2005",
      "category_2006_2015",
      "category_2016_2025"
    ),
    key = "decade",
    value = "category",
    id = "id"
  )


ggplot(
  sankey_long_b13,
  aes(
    x = decade,
    stratum = category,
    alluvium = id,
    y = n,
    fill = category
  )
) +
  geom_flow(
    aes.flow = "forward",
    alpha = 0.6
  ) +
  geom_stratum(
    aes(fill = after_stat(stratum)),
    width = 0.2
  ) +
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
    limits = c(
      "category_1986_1995",
      "category_1996_2005",
      "category_2006_2015",
      "category_2016_2025"
    ),
    labels = c(
      "1986-1995",
      "1996-2005",
      "2006-2015",
      "2016-2025"
    )
  ) +
  labs(
    x = "Decade",
    y = "Number of municipalities",
    fill = "Category"
  ) +
  theme_minimal()



## 7%

df_ForestCover_CD_MUN_change_b7 <- df_ForestCover_CD_MUN %>%
  mutate(
    change_1986_1995 = `1995` - `1986`,
    category_1986_1995 = case_when(
      abs(change_1986_1995) <= 0.07 * `1986` ~ "No change",
      change_1986_1995 > 0 ~ "Positive",
      TRUE ~ "Negative"
    ),
    
    change_1996_2005 = `2005` - `1996`,
    category_1996_2005 = case_when(
      abs(change_1996_2005) <= 0.07 * `1996` ~ "No change",
      change_1996_2005 > 0 ~ "Positive",
      TRUE ~ "Negative"
    ),
    
    change_2006_2015 = `2015` - `2006`,
    category_2006_2015 = case_when(
      abs(change_2006_2015) <= 0.07 * `2006` ~ "No change",
      change_2006_2015 > 0 ~ "Positive",
      TRUE ~ "Negative"
    ),
    
    change_2016_2025 = `2025` - `2016`,
    category_2016_2025 = case_when(
      abs(change_2016_2025) <= 0.07 * `2016` ~ "No change",
      change_2016_2025 > 0 ~ "Positive",
      TRUE ~ "Negative"
    )
  )



#check results
table(df_ForestCover_CD_MUN_change_b7$category_1986_1995)

table(df_ForestCover_CD_MUN_change_b7$category_1996_2005)

table(df_ForestCover_CD_MUN_change_b7$category_2006_2015)

table(df_ForestCover_CD_MUN_change_b7$category_2016_2025)

#all together
df_ForestCover_CD_MUN_change_b7 %>%
  dplyr::select(starts_with("category")) %>%
  pivot_longer(
    everything(),
    names_to = "decade",
    values_to = "category"
  ) %>%
  count(decade, category)

#write_xlsx(df_ForestCover_CD_MUN_change_b,     
# "Script7_DecadeChange_13.xlsx")

## sankey diagram

sankey_data_b7 <- df_ForestCover_CD_MUN_change_b7 %>%
  dplyr::select(
    category_1986_1995,
    category_1996_2005,
    category_2006_2015,
    category_2016_2025
  )

sankey_counts_b7 <- sankey_data_b7 %>%
  count(
    category_1986_1995,
    category_1996_2005,
    category_2006_2015,
    category_2016_2025
  )


# Convert wide data to long format
sankey_long_b7 <- sankey_counts_b7 %>%
  mutate(id = row_number()) %>%
  to_lodes_form(
    axes = c(
      "category_1986_1995",
      "category_1996_2005",
      "category_2006_2015",
      "category_2016_2025"
    ),
    key = "decade",
    value = "category",
    id = "id"
  )


ggplot(
  sankey_long_b7,
  aes(
    x = decade,
    stratum = category,
    alluvium = id,
    y = n,
    fill = category
    )
  ) +
  geom_flow(
    aes.flow = "forward",
    alpha = 0.6
  ) +
  geom_stratum(
    aes(fill = after_stat(stratum)),
    width = 0.2
  ) +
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
    limits = c(
      "category_1986_1995",
      "category_1996_2005",
      "category_2006_2015",
      "category_2016_2025"
    ),
    labels = c(
      "1986-1995",
      "1996-2005",
      "2006-2015",
      "2016-2025"
    )
  ) +
  labs(
    x = "Decade",
    y = "Number of municipalities",
    fill = "Category"
  ) +
  theme_minimal()

