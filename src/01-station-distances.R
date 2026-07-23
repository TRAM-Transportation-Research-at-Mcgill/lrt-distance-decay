# -----------------------------------------------------------------------------
# 01-station-distances.R
#
# Computes network distances from each REM user's home, work, and school
#   location to REM stations, and assigns each respondent to the station
#   they reported boarding or alighting at
#
# Distances are computed on a contracted OSM pedestrian network via dodgr
# The network is used for routing only and does not imply walking as the mode
#
# Code: Hongying Wu
# -----------------------------------------------------------------------------

# Packages ----
library(tidyverse)
library(dodgr)

input_dir <- "input"
output_dir <- "output"
dir.create(output_dir, showWarnings = FALSE)

# Read data ----
wave6 <- read_csv(file.path(input_dir, "PROTECTED_MMS_W6.csv"))

# Recode to match the survey response options; the remainder is fine
rem_stations <- read_csv(file.path(input_dir, "REM Stations_branches.csv")) %>%
  mutate(Name = case_when(
    Name == "CENTRAL STATION" ~ "Gare Centrale",
    Name == "EDOUARD-MONTPETIT" ~ "Édouard-Montpetit",
    Name == "COTE-DE-LIESSE" ~ "Côte-de-Liesse",
    Name == "SAINTE-DOROTHEE" ~ "Sainte-Dorothée",
    Name == "ILE-DES-SOEURS" ~ "Île-des-Soeurs",
    Name == "ILE-BIGRAS" ~ "Île-Bigras",
    Name == "MCGILL" ~ "McGill",
    Name == "VILLE-DE-MONT-ROYAL" ~ "Ville-de-Mont-Royal",
    Name == "YUL-MONTREAL-TRUDEAU-AIRPORT" ~ "YUL-Montréal-Trudeau-Airport",
    Name == "BASSIN PEEL (LOCATION TBD)" ~ "Bassin Peel (Location TBD)",
    Name == "L'ANSE-A-L'ORME" ~ "L'Anse-à-l'Orme",
    Name == "FAIRVIEW-POINTE-CLAIRE" ~ "Fairview-Pointe-Claire",
    TRUE ~ str_to_title(Name)
  ))

# Branches in operation at Wave 6: South Shore, Mont-Royal, North Shore
# Distances are computed to these stations only
stations_op <- rem_stations %>%
  filter(Branch %in% c("SS", "MT", "NS"))


# Walking graph ----

# The contracted graph is built once and cached
# To rebuild it, uncomment the block below
#
# The OSM extract is clipped to the Montréal CMA
# Distance is built on pedestrian network

# osm <- osmextract::oe_read(file.path(input_dir, "montreal_cma_osm.pbf"),
#                            layer = "lines")
# network_graph <- weight_streetnet(osm, wt_profile = "foot")
# network_graph <- network_graph[network_graph$component == 1, ] # keeps the largest connected component
# network_graph <- dodgr_contract_graph(network_graph)
# saveRDS(network_graph, file.path(input_dir, "network_graph.rds"))

network_graph <- readRDS(file.path(input_dir, "network_graph.rds"))


# REM users ----

# Respondents who used the REM, excluding those who report having ridden it
# only once to try it out. Those trips are not routine travel
users <- wave6 %>%
  filter(
    complete_and_valid == 1,
    REMUSED == "Yes",
    !(REMFREQ %in% "I just wanted to try it out")
  )

cat("REM users:", nrow(users), "\n")


# Reported locations ----

# Coordinates are stored as a lat;lon string
home <- users %>%
  select(id = uniqueID, loc = HOMELATLONG) %>%
  separate(loc, into = c("y", "x"), sep = ";", convert = TRUE) %>%
  drop_na()

work <- users %>%
  select(id = uniqueID, loc = WRKPIN) %>%
  separate(loc, into = c("y", "x"), sep = ";", convert = TRUE) %>%
  drop_na()

school <- users %>%
  select(id = uniqueID, loc = SCLOCATION) %>%
  separate(loc, into = c("y", "x"), sep = ";", convert = TRUE) %>%
  drop_na()

cat("Locations - home:", nrow(home),
    "| work:", nrow(work),
    "| school:", nrow(school), "\n")


# Distances to stations ----

destinations <- stations_op %>%
  select(id = Name, x = Longitude, y = Latitude)

locations <- list(home = home, work = work, school = school)
dist_tables <- list()

for (loc_name in names(locations)) {
  origins <- locations[[loc_name]]

  d <- dodgr_dists(network_graph, from = origins, to = destinations, shortest = TRUE)

  # Set dimnames explicitly, reshape then join on names, not on position
  dimnames(d) <- list(origins$id, destinations$id)

  dist_tables[[loc_name]] <- as.data.frame(as.table(d), stringsAsFactors = FALSE) %>%
    setNames(c("uniqueID", "station_name", "distance_m")) %>%
    drop_na(distance_m) %>%
    mutate(link_id = paste0(uniqueID, "-", station_name))

  cat(loc_name, ": ", nrow(origins), " origins, ",
      nrow(dist_tables[[loc_name]]), " reachable pairs\n", sep = "")
}

write_csv(dist_tables$home,
          file.path(output_dir, "w6_home_user_distances.csv"))
write_csv(dist_tables$work,
          file.path(output_dir, "w6_work_user_distances.csv"))
write_csv(dist_tables$school,
          file.path(output_dir, "w6_school_user_distances.csv"))


# Valid user trips ----

# Station at each end: REMACC if origin, REMEGRS if destination
trips <- users %>%
  select(uniqueID, REMORIGIN, REMDEST, REMACC, REMEGRS) %>%
  mutate(
    home_station = case_when(REMORIGIN == "Home" ~ REMACC,
                             REMDEST == "Home" ~ REMEGRS),
    work_station = case_when(REMORIGIN == "Work" ~ REMACC,
                             REMDEST == "Work" ~ REMEGRS),
    school_station = case_when(REMORIGIN == "School" ~ REMACC,
                               REMDEST == "School" ~ REMEGRS)
  ) %>%
  filter(REMORIGIN %in% c("Home", "Work", "School") |
           REMDEST %in% c("Home", "Work", "School")) %>%
  # Home has the priority, then work, then school
  mutate(station = coalesce(home_station, work_station, school_station)) %>%
  # Drops trips whose reported station is blank or not operated yet
  filter(station %in% stations_op$Name) %>%
  select(uniqueID, REMORIGIN, REMDEST, REMACC, REMEGRS, station)

cat("Valid user trips:", nrow(trips), "\n")

# writes a UTF-8 byte order mark so station names with accents open correctly
write_excel_csv(trips, file.path(output_dir, "w6_valid_user_trips.csv"))