# How far people travel to reach light rail stations?

The study examines access and egress catchment areas to the light rail system in Montréal by walking, public transit, and car modes.

## Repository Structure

```text
.
├── 01-station-distances.R
├── 02-mode-assignment.R
├── 03-distance-decay.R
├── input/
├── output/
├── README.md
```

### Scripts

* `01-station-distances.R`
  Builds an OpenStreetMap-based pedestrian network and calculates network distances between respondents’ home, work, or school locations and their reported REM stations.

* `02-mode-assignment.R`
  Assigns modes to the access and egress legs.

* `03-distance-decay.R`
  Fits distance-decay curves and generates the figure and summary tables reported in the paper.

## Data Availability

The Montréal Mobility Survey data used in this study are available at (links will be added later).

Create `input/` and `output/` in the project root, then place the downloaded files as follows:

```text
input/
├── mms_w6_public_use.csv
├── mms_w6_data_dictionary.csv
└── REM Stations_branches.csv

output/
├── w6_valid_user_trips.csv
├── w6_home_user_distances.csv
├── w6_work_user_distances.csv
└── w6_school_user_distances.csv
```

The four files in `output/` are produced by script 01, which requires
respondent coordinates and cannot be shared due to privacy protection.

`REM Stations_branches.csv` and `montreal_cma_osm.pbf` are used only by script 01. 
The station file is included for reference; the OSM extract is not shared and can be downloaded from Geofabrik.


## Software and Configuration

The analysis was conducted in R.

Results in the paper were produced under:

```
R version 4.3.0 (2023-04-21 ucrt)
Platform: x86_64-w64-mingw32/x64 (64-bit)
Running under: Windows 11 x64 (build 26100)

Attached packages:
  tidyverse_2.0.0   ggplot2_4.0.1   dplyr_1.1.4    tidyr_1.3.0
  readr_2.1.6       purrr_1.2.1     stringr_1.5.0  tibble_3.2.1
  forcats_1.0.0     lubridate_1.9.4
  dodgr_0.4.3       osmextract_0.6.0
  broom_1.0.12      scales_1.4.0
```

## Reproducing the Analysis

Because respondent coordinates are privacy protected, 01-station-distances.R is provided for documentation only.

To reproduce the analyses, tables, and figure, run:

```r
source("02-mode-assignment.R")
source("03-distance-decay.R")
```


## For Citation

Citation will be added after publication.
