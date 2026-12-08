library(tidyverse)
library(scales)

water_insecurity_2022 <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-01-28/water_insecurity_2022.csv",
  show_col_types = FALSE
)

water_insecurity_2023 <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-01-28/water_insecurity_2023.csv",
  show_col_types = FALSE
)

# Pull state names

water_insecurity_2022 <- water_insecurity_2022 %>%
  mutate(
    state = sub("^.*, ", "", name)
  )

water_insecurity_2023 <- water_insecurity_2023 %>%
  mutate(
    state = sub("^.*, ", "", name)
  )

# Join years and calculate change

state_2022 <- water_insecurity_2022 %>%
  mutate(
    residents_lacking_plumbing =
      total_pop * (percent_lacking_plumbing / 100)
  ) %>%
  group_by(state) %>%
  summarize(
    residents_2022 = sum(residents_lacking_plumbing, na.rm = TRUE),
    population_2022 = sum(total_pop, na.rm = TRUE),
    .groups = "drop"
  )

state_2023 <- water_insecurity_2023 %>%
  mutate(
    residents_lacking_plumbing =
      total_pop * (percent_lacking_plumbing / 100)
  ) %>%
  group_by(state) %>%
  summarize(
    residents_2023 = sum(residents_lacking_plumbing, na.rm = TRUE),
    population_2023 = sum(total_pop, na.rm = TRUE),
    .groups = "drop"
  )

state_change <- state_2022 %>%
  inner_join(
    state_2023,
    by = "state"
  ) %>%
  mutate(
    change_people =
      residents_2023 - residents_2022,
    
    change_per_100k =
      (change_people / population_2023) * 100000,
    
    absolute_change =
      abs(change_per_100k),
    
    direction =
      if_else(
        change_per_100k < 0,
        "Decrease",
        "Increase"
      )
  )

# Select Top 20 States

top20_states <- state_change %>%
  arrange(desc(absolute_change)) %>%
  slice_head(n = 20) %>%
  arrange(change_per_100k)

# Order counties from largest improvement to largest increase

top20_states <- top20_states %>%
  mutate(
    state = factor(state, levels = state),
    
    hjust_value = if_else(
      change_per_100k < 0,
      1.8,
      -0.8
    ),
    
    label_text = sprintf(
      "%+.1f",
      change_per_100k
    )
  )

max_change <- max(
  abs(top20_states$change_per_100k),
  na.rm = TRUE
)

label_buffer <- max_change * 0.25

# Create Plot

state_plot <- ggplot(
  top20_states,
  aes(
    x = change_per_100k,
    y = state
  )
) +
  
  geom_vline(
    xintercept = 0,
    linewidth = 0.8,
    color = "black",
    linetype = "dashed"
  ) +
  
  geom_segment(
    aes(
      x = 0,
      xend = change_per_100k,
      y = state,
      yend = state,
      color = direction
    ),
    linewidth = 1.3
  ) +
  
  geom_point(
    aes(
      color = direction
    ),
    size = 4
  ) +
  
  geom_text(
    aes(
      label = label_text,
      hjust = hjust_value
    ),
    size = 3.5,
    show.legend = FALSE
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
    title = "States with the Largest Changes in Plumbing Insecurity",
    subtitle = "Top 20 states ranked by change in residents lacking complete plumbing per 100,000 residents (2022–2023)",
    x = "Change in Residents Lacking Complete Plumbing per 100,000 Residents",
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

print(state_plot)