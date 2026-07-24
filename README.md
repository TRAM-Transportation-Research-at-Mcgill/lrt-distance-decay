# How far do people travel to reach light rail stations?

The study examines access and egress catchment areas to the light rail system in Montréal by walking, public transit, and car modes.

## Repository Structure

```text
.
├── 00_prepare_shared_data.R
├── 01_station_distances.R
├── 02_mode_assignment.R
├── 03_distance_decay.R
├── input/
├── output/
├── README.md
```

### Scripts

* `00_prepare_shared_data.R`
  Builds the data shared with the paper. Not part of the analysis chain. Run after script 02.
  
* `01_station_distances.R`
  Builds an OpenStreetMap-based pedestrian network and calculates network distances between respondents’ home, work, or school locations and their reported REM stations.

* `02_mode_assignment.R`
  Assigns modes to the access and egress legs.

* `03_distance_decay.R`
  Fits distance-decay curves and generates the figure and summary tables reported in the paper.

## Data Availability

The Montréal Mobility Survey data used in this study are available at (links will be added later).


Place the downloaded file in `input/`:

```text
input/
└── mms_w6_analysis.xlsx
└── REM Stations_branches.csv
```

The file holds two sheets. `data` is one row per leg, two rows per respondent. `data_dictionary` describes each variable.

The access leg is the leg between home and the boarding station, and the egress leg is the leg between the alighting station and work or school.

The full survey file including privacy information such as coordinates is not released. 

Distances to each station are not released either, since a set of distances to known locations could potentially be used to infer a respondent’s home location.

`REM Stations_branches.csv` and `montreal_cma_osm.pbf` are used only by script 01. The station file is included for reference. The OSM extract is not shared and can be downloaded from Geofabrik.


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
  readxl_1.4.3      writexl_1.5.0
```

## Reproducing the Analysis

Due to privacy protection, `01_station_distances.R` and `02_mode_assignment.R` are provided for documentation only.

To reproduce figure and tables, run:

```r
source("03_distance_decay.R")
```


## For Citation

Citation will be added after publication.
