library(dplyr)
library(leaflet)
library(tigris)
library(tidyverse)
library(sf)
library(ggplot2)
library(plotly)

# Load data
water_insecurity_2022 <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-01-28/water_insecurity_2022.csv')
water_insecurity_2023 <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-01-28/water_insecurity_2023.csv')
# Standardize GEOID column entries
water_insecurity_2023 <- water_insecurity_2023 %>% 
  mutate(geoid = str_pad(as.character(geoid),
                         width = 5,
                         side = "left",
                         pad = "0")) %>% 
  rename_with(toupper, 
              .cols = "geoid")
# Load counties as an sf object
counties <- counties(cb = TRUE,
                     year = 2023,
                     class = "sf")
# Shift counties map so that AK, HI, and PR are beneath lower 48
counties_shifted <- shift_geometry(input_sf = counties) %>% 
  st_make_valid() %>%
  st_cast("MULTIPOLYGON")
# Join water insecurity data with counties map
counties_map <- counties_shifted %>% 
  left_join(water_insecurity_2023,
            by = "GEOID") %>% 
  mutate(tooltip = paste0("% lacking plumbing: ",
                          round(percent_lacking_plumbing, 
                                digits = 3)))
# Assign ggplot to an object
p <- ggplot(counties_map) +
  geom_sf(aes(fill = percent_lacking_plumbing,
              text = tooltip),
          color = alpha("white", 
                        0.5),
          linewidth = 0.1) +
  scale_fill_viridis_c(name = "% lacking plumbing",
                       option = "magma") +
  theme_void()
# Make the plot
ggplotly(p, tooltip = "text")