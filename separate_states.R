library(dplyr)
library(tidyr)
water_insecurity_combined <- bind_rows(water_insecurity_2022, 
                                       water_insecurity_2023) %>% 
  separate_wider_delim(cols = name, 
                       delim = ", ", 
                       names = c("county", "state"))