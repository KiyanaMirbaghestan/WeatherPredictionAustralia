# Australian Water Quality & Weather Analysis (TidyTuesday)

An exploratory data analysis (EDA), statistical modeling, and geospatial visualization project in **R** investigating how precipitation and air temperature affect bacterial contamination (`Enterococci` levels) across Australian swimming sites.

## Overview & Key Analyses

1. **Data Wrangling & Integration:**
   - Loaded the **TidyTuesday (`2025-05-20`)** `water_quality` and `weather` datasets via `tidytuesdayR`.
   - Cleaned column names with `janitor` and joined environmental metrics by date using `dplyr`.

2. **Statistical & Regression Analysis:**
   - Evaluated the relationship between rainfall (`precipitation_mm`) and `Enterococci` bacteria concentration (`CFU/100ml`) using linear regression models (`lm`).
   - Categorized rainfall intensity levels and visualized bacterial distribution on a logarithmic scale using boxplots.
   - Analyzed correlations between daily minimum/maximum temperatures and precipitation levels.

3. **Time-Series & Regional Trends:**
   - Tracked daily temperature fluctuations (`min_temp_C`, `max_temp_C`, `mean_temp`) across regions such as **Sydney** and compared top swimming sites by cumulative rainfall.

4. **Geospatial Mapping:**
   - Built spatial distribution maps of heavy rainfall events ($\ge 10\text{ mm}$) and maximum temperatures across eastern Australia using `sf`, `rnaturalearth`, and `ggplot2`.

## Tech Stack
- **Language:** R
- **Libraries:** `tidyverse` (`dplyr`, `ggplot2`), `tidytuesdayR`, `lubridate`, `janitor`, `scales`, `sf`, `rnaturalearth`

## Files
- `water_quality_weather_analysis.R`: Complete R script containing data cleaning, regression models, time-series plots, and spatial visualizations.
