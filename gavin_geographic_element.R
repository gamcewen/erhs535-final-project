library(dplyr)
library(leaflet)
library(tigris)
library(tidyverse)
library(sf)
library(ggplot2)
library(plotly)
water_insecurity_2022 <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-01-28/water_insecurity_2022.csv')
water_insecurity_2023 <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-01-28/water_insecurity_2023.csv')

# The geometry columns are saved as text with the code to reproduce them.
water_insecurity_2022 <- water_insecurity_2022 |> 
  dplyr::mutate(
    geometry = purrr::map(geometry, \(geo) {
      eval(parse(text = geo))
    } )
  )
water_insecurity_2023 <- water_insecurity_2023 |> 
  dplyr::mutate(
    geometry = purrr::map(geometry, \(geo) {
      eval(parse(text = geo))
    } )
  )
water_insecurity_combined <- bind_rows(water_insecurity_2022, 
                                       water_insecurity_2023) %>% 
  separate_wider_delim(cols = name, 
                       delim = ", ", 
                       names = c("county", "state"))
water_insecurity_2023 <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-01-28/water_insecurity_2023.csv')
# The geometry columns are saved as text with the code to reproduce them.
water_insecurity_2023 <- water_insecurity_2023 %>% 
  dplyr::mutate(
    geometry = purrr::map(geometry, \(geo) {
      eval(parse(text = geo))
    } )
  )
water_insecurity_2023 <- water_insecurity_2023 %>% 
  mutate(geoid = str_pad(as.character(geoid),
                         width = 5,
                         side = "left",
                         pad = "0"))
county_map <- counties(cb = TRUE,
                       year = 2023,
                       class = "sf")
county_data <- county_map %>% 
  left_join(water_insecurity_2023,
            by = c("GEOID" = "geoid"))
p <- ggplot(county_data) +
  geom_sf(aes(fill = percent_lacking_plumbing),
          color = alpha("white", 0.5),
          linewidth = 0.1) +
  scale_fill_viridis_c(name = "% Lacking\nPlumbing",
                       option = "magma") +
  labs(title = "Water Insecurity Across US Counties (2023)") +
  theme_void()
# just show the text aesthetic in the tooltip
ggplotly(p)

