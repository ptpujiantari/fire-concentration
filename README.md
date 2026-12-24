# How concentrated are fire seasons in Southeast Asia?

R code and gridded data for the manuscript "How Concentrated Are Fire Seasons in Southeast Asia? A Comparative Analysis of Satellite-Detected Hotspots".

The study counts satellite detections in 11 Southeast Asian countries and compares fire seasons in nine. NOAA-20 VIIRS detections for 2019-2025 are the main dataset, and Suomi NPP VIIRS detections for 2012-2018 are a separate check.

## Figures and results

| Figure | Data |
|---|---|
| [1. Calendar loss map](paper_fig1_calendar_loss_map.png) | [Grid cells, 2019–2025](grid100_cells.csv) |
| [2. Calendar loss by country](paper_fig2_calendar_loss_by_country.png) | [2019–2025](summary_grid_countries.csv) · [2012–2018](summary_grid_countries_2012_2018.csv) |
| [3. Rainfall and fire timing](paper_fig3_rainfall_link.png) | [2019–2025](summary_grid_countries.csv) · [2012–2018](summary_grid_countries_2012_2018.csv) |
| [S1. Monthly fire patterns](figS1_monthly_patterns.png) | [Monthly profiles script](18_monthly_profiles.R) |

[Historical calendar results](summary_old_calendar.csv) · [Scripts](#how-to-run) · [Data files](#data-files) · [Sources](#sources)

## Requirements

R (4.3.3 was used). Script 06 also needs the `ncdf4` package. All other scripts use base R.

## How to run

Set this folder as the working directory. The gridded counts and rainfall are included, so the main analysis starts at script 07 and needs no download:

```
Rscript 07_grid_analysis.R
```

Set the environment variable `PERIOD=early` to repeat scripts 05, 06, 07, 11, 14, 15, 16, 17, 19 and 20 for 2012-2018:

```
PERIOD=early Rscript 07_grid_analysis.R
```

| Script | What it does |
|---|---|
| `01_count_hotspots.R` | Downloads the yearly NOAA-20 country files from NASA FIRMS (about 610 MB) and counts hotspots by month |
| `04_check_against_khine_2027.R` | Compares counts for mainland countries with Khine et al. (2027) |
| `05_grid_counts.R` | Counts hotspots on a 50 km grid (downloads any missing FIRMS files) |
| `06_grid_rainfall.R` | Downloads daily NOAA CMORPH rainfall and sums it by month on the 100 km grid |
| `07_grid_analysis.R` | Main analysis: concentration, calendar loss, rainfall link and tests |
| `08_old_calendar_test.R` | Applies a calendar from 2012-2018 to 2019-2025 |
| `09_paper_figures.R` | Draws the three figures (change `font` if Inter is not installed) |
| `10_fire_year_check.R` | Repeats calendar loss with July-June years |
| `11_rain_cycle_and_years.R` | Rainfall correlation with the seasonal cycle left in, and calendar loss by year |
| `12_check_against_li_2019.R` | Compares monthly shares for 2012-2017 with P. Li et al. (2019) |
| `13_central_sumatra_check.R` | Best three months by year in central Sumatra |
| `14_season_months_and_example.R` | Main fire months, corrected p values and the central Sumatra example |
| `15_malaysia_group_check.R` | Repeats the group comparison with Malaysia moved, left out or split |
| `16_review_checks.R` | Extra checks: hotspot weighting, split calendars, rainfall versions, season center, intervals with years resampled |
| `17_event_check.R` | Stable-season test: calendar loss expected by chance if the season never moved (groups the raw FIRMS hotspots itself and downloads missing files; `BOX_KM=25` for the cautious version; 1,000 sets can take 5 to 20 minutes) |
| `18_monthly_profiles.R` | Draws Figure S1, monthly fire patterns in four example cells |
| `19_july_june_rain.R` | Repeats the rainfall test with July-June years |
| `20_interval_check.R` | Intervals for calendar loss with years resampled too, with and without choosing the calendars again |

Scripts 02 and 03 belonged to an earlier regional version of the analysis and are not used in the paper.

## Data files

Files ending in `_2012_2018` hold the Suomi NPP period. The others hold 2019-2025.

| File | Contents |
|---|---|
| `firms_noaa20_monthly_by_class.csv` | Monthly NOAA-20 counts by region, type, confidence and day or night |
| `grid50_monthly_counts*.csv` | Monthly hotspot counts on the 50 km grid |
| `grid100_monthly_rain*.csv` | Monthly rainfall (mm) on the 100 km grid |
| `grid100_cells*.csv` | Results for each 100 km cell |
| `summary_grid_countries*.csv` | Results for each country |
| `loss_by_year*.csv` | Calendar loss for each country and year |
| `stable_season_test_*.csv` | Results of script 17, with 5 km and 25 km groups |
| `loss_intervals*.csv` | Results of script 20 |
| `summary_old_calendar.csv` | Results of script 08 |
| `borders.csv` | Country borders for Figure 1 |

The grids use the equal-area projection EPSG:6933. Unless a file says otherwise, counts include presumed vegetation fires (type 0) with nominal or high confidence, day and night.

## Notes

- NOAA-20 has no detections in the region on 19-22 July 2023, 30 September 2023 and 4 February 2024.
- Brunei and Singapore are counted but not compared, because their numbers are too small.

## Sources

- Active fires: NASA FIRMS, https://firms.modaps.eosdis.nasa.gov/country/, downloaded 22 December 2026 (https://doi.org/10.5067/VIIRS/VJ114IMG.002 and https://doi.org/10.5067/VIIRS/VNP14IMG.002)
- Rainfall: NOAA CMORPH, https://noaa-cdr-precip-cmorph-pds.s3.amazonaws.com/ (public NOAA bucket)
- Borders: Natural Earth, https://www.naturalearthdata.com/

## Use of AI

The R code was written with Claude (Anthropic), an AI assistant, under the direction of the author, who checked it.
