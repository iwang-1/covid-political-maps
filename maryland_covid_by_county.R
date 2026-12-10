
library(tidyverse)
library(COVID19)
library(maps)
library(scales)
library(viridis)
library(patchwork)
library(ggrepel)


clean_county <- function(x) {
  x %>%
    str_to_lower() %>%
    str_replace_all(" county", "") %>%
    str_replace_all("\\.", "") %>%
    str_replace_all("'", "") %>%
    str_replace_all("’", "") %>%
    str_replace_all("-", " ") %>%
    str_squish()
}


# level = 3 gives county-level data
covid_raw <- covid19(level = 3, verbose = FALSE)


md_covid <- covid_raw %>%
  filter(administrative_area_level_2 == "Maryland")

md_latest <- md_covid %>%
  group_by(administrative_area_level_3) %>%
  filter(date == max(date[!is.na(deaths) & !is.na(confirmed) & !is.na(population)], na.rm = TRUE)) %>%
  slice(1) %>%
  ungroup() %>%
  mutate(
    county_clean = clean_county(administrative_area_level_3),
    county_label = administrative_area_level_3,
    deaths_per_100k = deaths / population * 100000,
    cases_per_100k = confirmed / population * 100000,
    case_fatality_rate = deaths / confirmed
  ) %>%
  filter(
    !is.na(county_clean),
    !is.na(deaths_per_100k),
    !is.na(cases_per_100k),
    !is.na(population),
    population > 0,
    confirmed > 0
  )

latest_date <- max(md_latest$date, na.rm = TRUE)


election_raw <- read_csv(
  "2020_US_County_Level_Presidential_Results.csv",
  show_col_types = FALSE
)

md_election <- election_raw %>%
  filter(state_name == "Maryland") %>%
  mutate(
    county_clean = clean_county(county_name),
    dem_minus_gop = per_dem - per_gop,
    political_winner = if_else(dem_minus_gop > 0, "Democratic", "Republican")
  )


md_map <- map_data("county") %>%
  filter(region == "maryland") %>%
  rename(county_clean = subregion) %>%
  mutate(
    county_clean = clean_county(county_clean)
  )


md_map_full <- md_map %>%
  left_join(md_latest, by = "county_clean") %>%
  left_join(md_election, by = "county_clean")


md_map_full %>%
  distinct(county_clean, deaths_per_100k, dem_minus_gop) %>%
  filter(is.na(deaths_per_100k) | is.na(dem_minus_gop)) %>%
  arrange(county_clean)


county_centers <- md_map_full %>%
  group_by(county_clean) %>%
  summarize(
    long = mean(range(long)),
    lat = mean(range(lat)),
    deaths_per_100k = first(deaths_per_100k),
    dem_minus_gop = first(dem_minus_gop),
    county_label = first(county_label),
    .groups = "drop"
  )

# Political map labels:
# These counties were chosen to show strong Democratic and Republican examples.
political_labels <- county_centers %>%
  filter(county_clean %in% c("montgomery", "prince georges", "garrett", "baltimore city"))

# COVID map labels:
# Label the highest death-rate county, the lowest death-rate county,
# and Prince George's as a large, recognizable county.
# COVID map labels:
# Label the highest death-rate county, the lowest death-rate county,
# and two large, recognizable Democratic counties for comparison.
covid_labels <- county_centers %>%
  filter(
    deaths_per_100k == max(deaths_per_100k, na.rm = TRUE) |
      deaths_per_100k == min(deaths_per_100k, na.rm = TRUE) |
      county_clean %in% c("prince georges", "montgomery")
  )


political_map <- ggplot(md_map_full, aes(x = long, y = lat, group = group)) +
  geom_polygon(aes(fill = dem_minus_gop), color = "white", linewidth = 0.25) +
  geom_label_repel(
    data = political_labels,
    aes(x = long, y = lat, label = county_label),
    inherit.aes = FALSE,
    size = 3,
    fontface = "bold",
    fill = "white",
    alpha = 0.85,
    label.size = 0.2,
    box.padding = 0.4,
    point.padding = 0.3,
    min.segment.length = 0
  ) +
  coord_quickmap() +
  scale_fill_gradient2(
    low = "#ca0020",
    mid = "white",
    high = "#0571b0",
    midpoint = 0,
    labels = percent,
    na.value = "gray85"
  ) +
  labs(
    title = "Maryland's 2020 presidential vote margin",
    subtitle = "Blue counties voted more Democratic; red counties voted more Republican",
    fill = "Democratic margin",
    caption = "Source: 2020 US County Level Presidential Results CSV"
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


covid_death_map <- ggplot(md_map_full, aes(x = long, y = lat, group = group)) +
  geom_polygon(aes(fill = deaths_per_100k), color = "white", linewidth = 0.25) +
  geom_label_repel(
    data = covid_labels,
    aes(
      x = long,
      y = lat,
      label = paste0(county_label, "\n", round(deaths_per_100k), " deaths/100k")
    ),
    inherit.aes = FALSE,
    size = 3,
    fontface = "bold",
    fill = "white",
    alpha = 0.85,
    label.size = 0.2,
    box.padding = 0.4,
    point.padding = 0.3,
    min.segment.length = 0
  ) +
  coord_quickmap() +
  scale_fill_viridis_c(
    option = "magma",
    direction = -1,
    labels = comma,
    na.value = "gray85"
  ) +
  labs(
    title = "COVID deaths per 100,000 by Maryland county",
    subtitle = paste("County death rates are normalized by population as of", latest_date),
    fill = "Deaths per 100k",
    caption = "Source: COVID19 R package"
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


political_map

covid_death_map


combined_map <- political_map + covid_death_map +
  plot_annotation(
    title = "Maryland political geography and COVID death rates by county",
    subtitle = "The maps compare 2020 presidential vote margin with COVID deaths per 100,000 people",
    caption = "Note: These maps show geographic association, not causation. Other factors such as age, income, density, healthcare access, and vaccination may also affect death rates.",
    theme = theme(
      plot.title = element_text(face = "bold", size = 18),
      plot.subtitle = element_text(size = 11),
      plot.caption = element_text(size = 9)
    )
  )

combined_map


ggsave(
  filename = "figures/maryland_political_covid_maps.png",
  plot = combined_map,
  width = 15,
  height = 7,
  dpi = 300
)