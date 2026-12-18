library(terra) 
library(sf)  

library(tidyverse)
library(tidyr)  
library(dplyr)  
library(ggplot2)  
library(landscapemetrics)
#

library(raster)
library(scales)

#install.packages("writexl") # only once
library(writexl)
#install.packages("readxl")  # only once
library(readxl)

getwd()
## setwd("/home/verena/Documents/Project/WorkSpace/Results")
## setwd("/home/verena/Documents/Project/WorkSpace")

BinaryFiles_forest <- list.files(
  "Forest_Binary",
  pattern = "forest.*_binary\\.tif$",
  full.names = TRUE
)

BinaryFiles_forest
print(BinaryFiles_forest)

ForestCount_pixel <- data.frame(
  year = integer(),
  forest_pixels = numeric()
)

for (f in BinaryFiles_forest) {
  r <- rast(f)
  # count forest pixels (value = 1)
  n_forest <- global(r, "sum", na.rm = TRUE)[1,1]
  # extract year from filename
  year <- as.numeric(sub("forest(\\d{4}).*\\.tif$", "\\1", basename(f)))
  ForestCount_pixel <- rbind(
    ForestCount_pixel,
    data.frame(
      year = year,
      forest_pixels = n_forest
    )
  )
}

#------ test if binary files only contain 1 and 0

r <- rast("Forest_Binary/forest1988_binary.tif"[1])

freq(r)

#-------------

setwd("/home/verena/Documents/Project/WorkSpace/Results")

write_xlsx(
  ForestCount_pixel,
  "Script2_ForestCount_pixel.xlsx"
)

## ForestCount_pixel <- read_xlsx("Script2_ForestCount_pixel.xlsx")

ForestCount_pixel <- ForestCount_pixel[order(ForestCount_pixel$year), ]

ForestCount_pixel


ggplot(ForestCount_pixel,
       aes(x = year, y = forest_pixels)) +
  geom_line() +
  geom_point() +
  labs(
  title = "Forest cover over time",
  x = "Year",
  y = "Number of forest pixels"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  geom_vline(xintercept = 2001, color = "deeppink") +
  geom_vline(xintercept = 2015, color = "lightsalmon") +
  scale_x_continuous(breaks = seq(min(ForestCount_pixel$year), max(ForestCount_pixel$year), by = 1)) +
  scale_y_continuous(labels = comma)

##mha instead of pixel number

ggplot(ForestCount_pixel,
       aes(x = year, y = forest_pixels)) +
  geom_line() +
  geom_point() +
  labs(
    title = "Forest cover over time",
    x = "Year",
    y = "Forest cover (mha)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  geom_vline(xintercept = 2001, color = "deeppink") +
  geom_vline(xintercept = 2015, color = "lightsalmon") +
  scale_x_continuous(breaks = seq(min(ForestCount_pixel$year), max(ForestCount_pixel$year), by = 1)) +
  scale_y_continuous(
    labels = function(x) round(x * 0.09 / 1e6, 1)
  )


##remove 1985 to only have 40 years and plot again

ForestCount_pixel_40 <- ForestCount_pixel[-1, ]

head(ForestCount_pixel_40)

write_xlsx(ForestCount_pixel_40, "Script2_ForestCount_pixel_40.xlsx")


ggplot(ForestCount_pixel_40,
       aes(x = year, y = forest_pixels)) +
  geom_line() +
  geom_point() +
  labs(
    title = "Forest cover over time",
    x = "Year",
    y = "Number of forest pixels"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  geom_vline(xintercept = 2001, color = "deeppink") +
  geom_vline(xintercept = 2015, color = "lightsalmon") +
  scale_x_continuous(breaks = seq(min(ForestCount_pixel_40$year), max(ForestCount_pixel_40$year), by = 1)) +
  scale_y_continuous(labels = comma)

##mha instead of pixel number

ggplot(ForestCount_pixel_40,
       aes(x = year, y = forest_pixels)) +
  geom_line() +
  geom_point() +
  labs(x = "Year",
    y = "Forest cover (mha)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  geom_vline(xintercept = 2001, color = "slategrey") +
  geom_vline(xintercept = 2015, color = "slategrey") +
  scale_x_continuous(breaks = seq(min(ForestCount_pixel_40$year), max(ForestCount_pixel_40$year), by = 1)) +
  scale_y_continuous(
    breaks = seq(0, 1e9, by = 0.5 * 1e6 / 0.09),
    labels = function(x) round(x * 0.09 / 1e6, 1)
  )








