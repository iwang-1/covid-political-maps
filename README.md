# covid-political-maps

R script that joins state-level COVID-19 data (the `COVID19` package) with 2020 presidential results (county data summed to states) and draws side-by-side US maps of political lean and COVID outcomes.

- `us_covid_vs_vote.R`: data prep and plots (tidyverse, `maps`, patchwork, ggrepel)
- `2020_US_County_Level_Presidential_Results.csv`: county vote totals used as input
- `figures/us_political_covid_maps.png`: the saved output

Needs network access on first run to download the COVID-19 data. Not re-run for this repository.
