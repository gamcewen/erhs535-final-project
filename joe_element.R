library(tidyverse)
library(scales)

water_insecurity_2022 <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-01-28/water_insecurity_2022.csv"
)

water_insecurity_2023 <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-01-28/water_insecurity_2023.csv"
)

# Residents lacking plumbing

county_2022 <- water_insecurity_2022 %>%
  transmute(
    geoid,
    name,
    lacking_plumbing_2022 =
      total_pop * (percent_lacking_plumbing / 100)
  )

county_2023 <- water_insecurity_2023 %>%
  transmute(
    geoid,
    name,
    lacking_plumbing_2023 =
      total_pop * (percent_lacking_plumbing / 100)
  )

# Join years and calculate change

county_change <- county_2022 %>%
  inner_join(
    county_2023,
    by = c("geoid", "name")
  ) %>%
  mutate(
    change_people =
      lacking_plumbing_2023 -
      lacking_plumbing_2022,
    
    abs_change =
      abs(change_people),
    
    direction =
      if_else(
        change_people < 0,
        "Decrease",
        "Increase"
      )
  )

# Top 20, absolute change

top20_counties <- county_change %>%
  arrange(desc(abs_change)) %>%
  slice_head(n = 20)

# Order counties from largest improvement to largest increase

top20_counties <- top20_counties %>%
  arrange(change_people) %>%
  mutate(
    name = factor(
      name,
      levels = name
    )
  )

max_change <- max(
  abs(top20_counties$change_people),
  na.rm = TRUE
)

label_buffer <- max_change * 0.08

# Create plot

county_plot <- ggplot(
  top20_counties,
  aes(
    x = change_people,
    y = name
  )
) +
  
  geom_vline(
    xintercept = 0,
    color = "black",
    linewidth = 0.8,
    linetype = "dashed"
  ) +
  
  geom_segment(
    aes(
      x = 0,
      xend = change_people,
      y = name,
      yend = name,
      color = direction
    ),
    linewidth = 1.25
  ) +
  
  geom_point(
    aes(
      color = direction
    ),
    size = 4
  ) +
  
  geom_text(
    aes(
      label = comma(round(change_people))
    ),
    hjust = ifelse(
      top20_counties$change_people < 0,
      1.6,
      -0.6
    ),
    size = 3.3
  ) +
  
  scale_color_manual(
    values = c(
      "Decrease" = "#1F78B4",
      "Increase" = "#E31A1C"
    ),
    name = "Direction of Change"
  ) +
  
  scale_x_continuous(
    labels = comma
  ) +
  
  coord_cartesian(
    xlim = c(
      -(max_change + label_buffer),
      (max_change + label_buffer)
    )
  ) +
  
  labs(
    title = "Counties with the Largest Changes in Plumbing Insecurity",
    subtitle = "Top 20 counties ranked by change in residents lacking complete plumbing, 2022–2023",
    x = "Change in Residents Lacking Complete Plumbing",
    y = NULL
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    plot.title = element_text(
      face = "bold",
      size = 14
    ),
    plot.subtitle = element_text(
      size = 11
    ),
    legend.position = "top",
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.y = element_text(size = 9)
  )

county_plot

ggsave(
  filename = "top20_counties_diverging.png",
  plot = county_plot,
  width = 11,
  height = 8,
  dpi = 300
)