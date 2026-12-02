library(dplyr)
library(leaflet)
library(tigris)
library(tidyverse)
library(sf)
library(ggplot2)
library(plotly)
water_insecurity_2022 <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-01-28/water_insecurity_2022.csv')
water_insecurity_2023 <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-01-28/water_insecurity_2023.csv')

water_insecurity_combined <- bind_rows(water_insecurity_2022, 
                                       water_insecurity_2023) %>% 
  separate_wider_delim(cols = name, 
                       delim = ", ", 
                       names = c("county", "state"))
water_insecurity_2023 <- water_insecurity_2023 %>% 
  mutate(geoid = str_pad(as.character(geoid),
                         width = 5,
                         side = "left",
                         pad = "0")) %>% 
  rename_with(toupper, .cols = "geoid")
counties <- counties(cb = TRUE,
                     year = 2023,
                     class = "sf")
county_map <- counties %>% 
  left_join(water_insecurity_2023,
            by = "GEOID")
p <- ggplot(county_map) +
  geom_sf(aes(fill = percent_lacking_plumbing),
          color = alpha("white", 0.5),
          linewidth = 0.1) +
  scale_fill_viridis_c(name = "% Lacking Plumbing",
                       option = "magma") +
  labs(title = "Water Insecurity Across US Counties (2023)") +
  theme_void()

ggplotly(p)

