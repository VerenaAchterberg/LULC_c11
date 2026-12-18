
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
setwd("/home/verena/Documents/Project/WorkSpace/Results")

df_ForestCover_CD_MUN <- read_xlsx("Script6_forest_municipality_ha_wide_40.xlsx")


  #create the function

classify_change_3.4 <- function(start, end, threshold = 0.034) {
  
  # Calculate lower and upper boundaries
  start_lower <- start * (1 - threshold)
  start_upper <- start * (1 + threshold)
  
  end_lower <- end * (1 - threshold)
  end_upper <- end * (1 + threshold)
  
  # Classify changes
  case_when(
    end_lower > start_upper ~ "Positive",
    end_upper < start_lower ~ "Negative",
    TRUE ~ "No change"
  )
}


    #apply it to my data

forest_change_3.4 <- df_ForestCover_CD_MUN %>%
  mutate(
    category_1986_1995 = classify_change_3.4(
      .data[["1986"]], .data[["1995"]]
    ),
    
    category_1996_2005 = classify_change_3.4(
      .data[["1996"]], .data[["2005"]]
    ),
    
    category_2006_2015 = classify_change_3.4(
      .data[["2006"]], .data[["2015"]]
    ),
    
    category_2016_2025 = classify_change_3.4(
      .data[["2016"]], .data[["2025"]]
    )
  )

#count municipalities
forest_change_3.4 %>%
  count(category_1986_1995)  #test

category_counts <- forest_change_3.4 %>%  #for all
  dplyr::select(starts_with("category_")) %>%
  pivot_longer(
    cols = everything(),
    names_to = "decade",
    values_to = "category"
  ) %>%
  count(decade, category)

category_counts


#sankey diagram

sankey_counts_3.4 <- forest_change_3.4 %>%
  dplyr::select(
    category_1986_1995,
    category_1996_2005,
    category_2006_2015,
    category_2016_2025
  ) %>%
  tidyr::drop_na() %>%
  dplyr::count(
    category_1986_1995,
    category_1996_2005,
    category_2006_2015,
    category_2016_2025,
    name = "n"
  )


sankey_counts_3.4

sankey_long_3.4 <- sankey_counts_3.4 %>%
  mutate(alluvium = row_number()) %>%
  pivot_longer(
    cols = starts_with("category_"),
    names_to = "decade",
    values_to = "category"
  ) %>%
  mutate(
    decade = factor(
      decade,
      levels = c(
        "category_1986_1995",
        "category_1996_2005",
        "category_2006_2015",
        "category_2016_2025"
      ),
      labels = c(
        "1986–1995",
        "1996–2005",
        "2006–2015",
        "2016–2025"
      )
    ),
    category = factor(
      category,
      levels = c("Positive", "No change", "Negative")
    )
  )


ggplot(
  sankey_long_3.4,
  aes(
    x = decade,
    stratum = category,
    alluvium = alluvium,
    y = n,
    fill = category
    )
  ) + geom_flow(
    aes.flow = "forward",
    alpha = 0.6
    ) +
  geom_stratum(
    aes(fill = after_stat(stratum)),
    width = 0.25
    ) +
  geom_text(
    stat = "stratum",
    aes(label = paste(after_stat(stratum), "\n(n=", after_stat(count), ")")),
    size = 3
  ) + 
  scale_fill_manual(
    values = c(
      "Positive" = "forestgreen",
      "No change" = "grey70",
      "Negative" = "firebrick"
      )
    ) +
  labs(
    x = "Decade",
    y = "Number of municipalities",
    fill = "Forest cover change"
    ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(size = 11),
    axis.text.y = element_text(size = 10),
    legend.position = "right"
    )


#summarize in table

status_table <- forest_change_3.4 %>%
  dplyr::select(starts_with("category_")) %>%
  pivot_longer(
    cols = everything(),
    names_to = "decade",
    values_to = "status"
  ) %>%
  count(status, decade) %>%
  pivot_wider(
    names_from = decade,
    values_from = n,
    values_fill = 0
  )

status_table <- status_table %>%
  rename(
    `1986-1995` = category_1986_1995,
    `1996-2005` = category_1996_2005,
    `2006-2015` = category_2006_2015,
    `2016-2025` = category_2016_2025
  )

status_table





#check sum of all forest cover across decades with this threshold

forest_total <- df_ForestCover_CD_MUN %>%
  dplyr::select(dplyr::all_of(as.character(1986:2025))) %>%
  summarise(
    across(
      everything(),
      ~ sum(.x, na.rm = TRUE)
    )
  )

total_classify_change_0.34 <- function(start, end, threshold = 0.034) {
  
  start_lower <- start * (1 - threshold)
  start_upper <- start * (1 + threshold)
  
  end_lower <- end * (1 - threshold)
  end_upper <- end * (1 + threshold)
  
  case_when(
    is.na(start) | is.na(end) ~ NA_character_,
    end_lower > start_upper ~ "Positive",
    end_upper < start_lower ~ "Negative",
    TRUE ~ "No change"
  )
}

total_decades_0.34 <- tibble(
  decade = c(
    "1986-1995",
    "1996-2005",
    "2006-2015",
    "2016-2025"
  ),
  
  start_ha = c(
    forest_total[["1986"]],
    forest_total[["1996"]],
    forest_total[["2006"]],
    forest_total[["2016"]]
  ),
  
  end_ha = c(
    forest_total[["1995"]],
    forest_total[["2005"]],
    forest_total[["2015"]],
    forest_total[["2025"]]
  )
)


total_decades_0.34 <- total_decades_0.34 %>%
  mutate(
    change_ha = end_ha - start_ha,
    
    change_percent = 100 * change_ha / start_ha,
    
    start_lower = start_ha * 0.966,
    start_upper = start_ha * 1.034,
    
    end_lower = end_ha * 0.966,
    end_upper = end_ha * 1.034,
    
    category = total_classify_change_0.34(
      start_ha,
      end_ha,
      threshold = 0.034
    )
  )

print(total_decades_0.34)










