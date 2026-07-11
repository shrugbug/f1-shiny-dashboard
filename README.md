# F1 Driver Performance Tracker — R Shiny Dashboard

An interactive **R Shiny** dashboard for exploring 2023 Formula 1 race performance,
built on a modular data-ingestion pipeline over the free **OpenF1 REST API**.

## Features

- **Interactive dashboard**: filter by race, highlight specific drivers, and switch
  between metrics (gap to leader, fastest lap) with reactive plots and sortable tables.
- **Modular API ingestion**: `scripts/fetch_openf1_2023.R` pulls a full season from
  the OpenF1 API using `httr::RETRY` (resilient to rate limits) and `jsonlite`, then
  caches the result locally so the app runs fully offline.
- **Clean separation of concerns**: UI/server logic in `app.R`, reusable helpers in
  `R/utils.R`, cached data in `data/`.

## Run

```r
# from the project directory
shiny::runApp()
```

Requires R with `shiny`, `tidyverse`, `lubridate`, `DT`, and `glue`. The app reads
cached season data from `data/openf1_season_2023.rds` — no API key or internet needed
to run it.

## Refresh the data (optional)

```r
source("scripts/fetch_openf1_2023.R")   # re-pulls the season from the OpenF1 API
```

## Files

| Path | Contents |
|------|----------|
| `app.R` | Shiny UI + server |
| `R/utils.R` | Data-shaping and plotting helpers |
| `scripts/fetch_openf1_2023.R` | OpenF1 API ingestion pipeline |
| `data/` | Cached 2023 season (`.rds` / `.csv`) |
| `about.Rmd` / `about.html` | Project background |
