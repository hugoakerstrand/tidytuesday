# Load packages ----------------------------------------------------------------
library(tidyverse)
library(countrycode)
library(ggtext)
here::i_am("2025/2025-10-14/ggplot_4_0_layout.R")
library(here)

# Read data --------------------------------------------------------------------
food_security <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-10-14/food_security.csv')

# Process data -----------------------------------------------------------------
ppp_data <- food_security |> 
  
  # Filter on PPP data
  filter(Item == "Gross domestic product per capita, PPP, (constant 2021 international $)") |> 
  
  # Assign a `Continent` given `Area`
  mutate(Continent = countrycode(Area, origin = "country.name", destination = "continent"), .before = Area) |> 
  
  # Drop NA from Continent to clean up data
  drop_na(Continent) |> 
  
  # Find the `Area` with the largest increase in `Value`, by `Continent` 
  mutate(value_difference = Value[Year_Start == max(Year_Start)] - 
           Value[Year_Start == min(Year_Start)], 
         .by = Area, .before = 1) |> 
  mutate(is_max_increase = ifelse(value_difference == max(value_difference), TRUE, FALSE), 
         .by = Continent, .before = 1)
  

# Plot data --------------------------------------------------------------------

# Combine lines in each facet to visualize: 1) total data (grey), 2) facet data (black),
# 3) maximum increase (red)
ppp_data |> 
  ggplot() +
  
  # Total data
  geom_line(aes(x = Year_Start, y = Value, group = Area), color = "grey80", size = 1, layout = "fixed") +
  
  # Facet data
  geom_line(aes(x = Year_Start, y = Value, group = Area), color = "grey10", size = 1) +
  
  # Maximum increase
  geom_line(data = filter(ppp_data, is_max_increase), aes(x = Year_Start, y = Value), color = "red", size = 2) +
  
  # Add annotation for the maximum increase
  geom_label(data = filter(ppp_data, is_max_increase & Year_Start == max(Year_Start)), 
            aes(x = Year_Start, y = Value, label = Area), 
            vjust = -1, hjust = 1, color = "red", size = 4, border.colour = "white") +
  
  # Facets
  facet_wrap(~ Continent) +
  
  # Scale formatting
  scale_y_continuous(labels = scales::comma) +
  scale_x_continuous(breaks = seq(2000, 2025, by = 6), limits = c(2005, 2024), expand = expansion(mult =c(0.05, 0.05))) +
  
  # Labels
  labs(title = "**TidyTuesday 2025-10-14**",
       subtitle = "Maximum change per `Continent` is shown in red.",
       y = "GDP per capita, PPP (constant 2021 international $)",
       x = NULL,
       caption = "**Source**: *FAO & TidyTuesday* | **Graphic**: *Hugo Åkerstrand*") +
  theme(plot.caption = element_markdown(size = 10), plot.title = element_markdown())

  # Save
  ggsave(here("2025/2025-10-14/ggplot_4_0_layout.png"), width = 8, height = 6, units = "in", dpi = 600)

