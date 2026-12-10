library(tidyverse)
library(COVID19)
library(maps)
library(scales)
library(viridis)
library(patchwork)
library(ggrepel)

clean_state_name <- function(state_name) {
  state_name %>%
    str_to_lower() %>%
    str_replace_all("\\.", "") %>%
    str_replace_all("'", "") %>%
    str_replace_all("’", "") %>%
    str_replace_all("-", " ") %>%
    str_squish()
}

covid_data <- covid19(level = 2, verbose = FALSE)

us_covid <- covid_data %>%
  filter(administrative_area_level_1 == "United States")

us_latest <- us_covid %>%
  group_by(administrative_area_level_2) %>%
  filter(date == max(date[!is.na(deaths) & !is.na(confirmed) & !is.na(population)], na.rm = TRUE)) %>%
  slice(1) %>%
  ungroup() %>%
  mutate(
    clean_state = clean_state_name(administrative_area_level_2),
    state_label = administrative_area_level_2,
    deaths_per_100k = deaths / population * 100000,
    cases_per_100k = confirmed / population * 100000,
    case_fatality_rate = deaths / confirmed
  ) %>%
  filter(
    !is.na(clean_state),
    !is.na(deaths_per_100k),
    !is.na(cases_per_100k),
    !is.na(population),
    population > 0,
    confirmed > 0
  )

latest_covid_date <- max(us_latest$date, na.rm = TRUE)

election_data <- read_csv(
  "2020_US_County_Level_Presidential_Results.csv",
  show_col_types = FALSE
)

us_election <- election_data %>%
  group_by(state_name) %>%
  summarize(
    democratic_votes = sum(votes_dem, na.rm = TRUE),
    republican_votes = sum(votes_gop, na.rm = TRUE),
    total_votes = sum(total_votes, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    clean_state = clean_state_name(state_name),
    democratic_percent = democratic_votes / total_votes,
    republican_percent = republican_votes / total_votes,
    democratic_margin = democratic_percent - republican_percent,
    political_winner = if_else(democratic_margin > 0, "Democratic", "Republican")
  )

us_map <- map_data("state") %>%
  rename(clean_state = region) %>%
  mutate(
    clean_state = clean_state_name(clean_state)
  )

us_map_data <- us_map %>%
  left_join(us_latest, by = "clean_state") %>%
  left_join(us_election, by = "clean_state")

us_label_positions <- us_map_data %>%
  group_by(clean_state) %>%
  summarize(
    longitude = mean(range(long)),
    latitude = mean(range(lat)),
    deaths_per_100k = first(deaths_per_100k),
    democratic_margin = first(democratic_margin),
    state_label = first(state_label),
    .groups = "drop"
  ) %>%
  filter(
    !is.na(deaths_per_100k),
    !is.na(democratic_margin)
  )

political_state_labels <- bind_rows(
  us_label_positions %>% slice_max(democratic_margin, n = 2),
  us_label_positions %>% slice_min(democratic_margin, n = 2)
) %>%
  distinct(clean_state, .keep_all = TRUE) %>%
  mutate(
    political_margin_label = if_else(
      democratic_margin >= 0,
      paste0(percent(democratic_margin, accuracy = 1), " Democratic margin"),
      paste0(percent(abs(democratic_margin), accuracy = 1), " Republican margin")
    ),
    label_text = paste0(state_label, "\n", political_margin_label),
    label_longitude = case_when(
      clean_state == "wyoming" ~ -121,
      clean_state == "west virginia" ~ -76,
      clean_state == "vermont" ~ -68,
      clean_state == "district of columbia" ~ -63,
      TRUE ~ longitude
    ),
    label_latitude = case_when(
      clean_state == "wyoming" ~ 39.5,
      clean_state == "west virginia" ~ 29.8,
      clean_state == "vermont" ~ 47.5,
      clean_state == "district of columbia" ~ 40.8,
      TRUE ~ latitude
    )
  )

covid_state_labels <- bind_rows(
  us_label_positions %>% slice_max(deaths_per_100k, n = 2),
  us_label_positions %>% slice_min(deaths_per_100k, n = 2)
) %>%
  distinct(clean_state, .keep_all = TRUE) %>%
  mutate(
    label_text = paste0(state_label, "\n", round(deaths_per_100k), " deaths/100k"),
    label_longitude = case_when(
      clean_state == "arizona" ~ -116,
      clean_state == "west virginia" ~ -69,
      clean_state == "vermont" ~ -66,
      clean_state == "utah" ~ -122,
      TRUE ~ longitude
    ),
    label_latitude = case_when(
      clean_state == "arizona" ~ 29.5,
      clean_state == "west virginia" ~ 36.0,
      clean_state == "vermont" ~ 46.5,
      clean_state == "utah" ~ 37.0,
      TRUE ~ latitude
    )
  )

political_map_us <- ggplot(us_map_data, aes(x = long, y = lat, group = group)) +
  geom_polygon(aes(fill = democratic_margin), color = "white", linewidth = 0.2) +
  geom_segment(
    data = political_state_labels,
    aes(x = longitude, y = latitude, xend = label_longitude, yend = label_latitude),
    inherit.aes = FALSE,
    linewidth = 0.35,
    color = "gray25"
  ) +
  geom_label(
    data = political_state_labels,
    aes(x = label_longitude, y = label_latitude, label = label_text),
    inherit.aes = FALSE,
    size = 3,
    fontface = "bold",
    fill = "white",
    alpha = 0.92,
    label.size = 0.2
  ) +
  coord_map("polyconic") +
  scale_fill_gradient2(
    low = "#ca0020",
    mid = "white",
    high = "#0571b0",
    midpoint = 0,
    limits = c(-0.45, 0.45),
    oob = scales::squish,
    breaks = c(-0.45, -0.25, 0, 0.25, 0.45),
    labels = c(
      "45% Republican",
      "25% Republican",
      "Even",
      "25% Democratic",
      "45% Democratic"
    ),
    na.value = "gray85"
  ) +
  labs(
    title = "2020 Presidential Margin by State",
    subtitle = "Blue states voted more Democratic; Red states voted more Republican",
    fill = "Vote Margin",
    caption = "Source: 2020 U.S. County-Level Presidential Results CSV"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 10),
    plot.caption = element_text(size = 8),
    legend.title = element_text(size = 9),
    legend.text = element_text(size = 8),
    legend.position = "right"
  )

covid_death_map_us <- ggplot(us_map_data, aes(x = long, y = lat, group = group)) +
  geom_polygon(aes(fill = deaths_per_100k), color = "white", linewidth = 0.2) +
  geom_segment(
    data = covid_state_labels,
    aes(x = longitude, y = latitude, xend = label_longitude, yend = label_latitude),
    inherit.aes = FALSE,
    linewidth = 0.35,
    color = "gray25"
  ) +
  geom_label(
    data = covid_state_labels,
    aes(x = label_longitude, y = label_latitude, label = label_text),
    inherit.aes = FALSE,
    size = 3,
    fontface = "bold",
    fill = "white",
    alpha = 0.92,
    label.size = 0.2
  ) +
  coord_map("polyconic") +
  scale_fill_viridis_c(
    option = "magma",
    direction = -1,
    labels = comma,
    na.value = "gray85"
  ) +
  labs(
    title = "COVID Deaths per 100,000 by State",
    subtitle = paste("State death rates are normalized by population as of", latest_covid_date),
    fill = "Deaths per 100k",
    caption = "Source: COVID19 R Package"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 10),
    plot.caption = element_text(size = 8),
    legend.title = element_text(size = 9),
    legend.text = element_text(size = 8),
    legend.position = "right"
  )

combined_map_us <- political_map_us + covid_death_map_us +
  plot_annotation(
    title = "U.S. Political Geography and COVID Death Rates by State",
    subtitle = "The maps compare 2020 presidential vote margin with COVID deaths per 100,000 people",
    caption = "The political map labels the two most Democratic and two most Republican areas. The COVID map labels the two states with the highest and lowest death rates.",
    theme = theme(
      plot.title = element_text(face = "bold", size = 18),
      plot.subtitle = element_text(size = 11),
      plot.caption = element_text(size = 9, hjust = 0)
    )
  )

combined_map_us

ggsave(
  filename = "figures/us_political_covid_maps.png",
  plot = combined_map_us,
  width = 15,
  height = 7,
  dpi = 300
)