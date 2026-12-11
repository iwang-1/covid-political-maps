# covid-political-maps

[![License: MIT](https://img.shields.io/badge/license-MIT-green.svg)](LICENSE)

R script that joins state-level COVID-19 data (the `COVID19` package) with 2020 presidential results (county data summed to states) and draws side-by-side US maps of political lean and COVID outcomes.

- `us_covid_vs_vote.R`: state-level data prep and plots (tidyverse, `maps`, patchwork, ggrepel)
- `maryland_covid_by_county.R`: the same comparison for Maryland counties
- `2020_US_County_Level_Presidential_Results.csv`: county vote totals used as input
- `figures/`: saved maps (`us_political_covid_maps.png`, `maryland_political_covid_maps.png`)

Needs network access on first run to download the COVID-19 data. Neither script was re-run for this repository.
