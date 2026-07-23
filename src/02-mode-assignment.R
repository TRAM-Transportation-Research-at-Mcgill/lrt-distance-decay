# -----------------------------------------------------------------------------
# 02-mode-assignment.R
#
# Assigns one mode to the access leg and one to the egress leg
# for each home-based REM trip, and attaches the network distance of each leg
#
# The survey records which modes were used on the trip as a whole,
# not which mode was used on which leg. Modes are assigned by priority rule.
# Car was assumed to take the home end,
# then among the remaining modes the higher priority takes the longer leg
#
# Code: Hongying Wu
# -----------------------------------------------------------------------------

# Packages ----
library(tidyverse)

input_dir <- "input"
output_dir <- "output"
dir.create(output_dir, showWarnings = FALSE)

# Read data ----
w6 <- read.csv(file.path(input_dir, "mms_w6_public_use.csv")) %>%
  filter(complete_and_valid == 1) %>%
  select(uniqueID, REMORIGIN, REMDEST, REMACC, REMEGRS,
         starts_with("REMMODES."),
         CARACCESS, HHSIZE, imputed_incomes, GENDER, approx_age) %>%
  mutate(
    CARACCESS = case_when(
      CARACCESS == "None" ~ 0,
      CARACCESS == "1" ~ 1,
      CARACCESS == "2" ~ 2,
      CARACCESS == "3" ~ 3,
      CARACCESS == "4" ~ 4,
      CARACCESS == "5+" ~ 5,
      TRUE ~ NA_real_ # "Prefer not to answer"
    ),
    HHSIZE = case_when(
      HHSIZE == "8 or more" ~ 8,
      TRUE ~ suppressWarnings(as.numeric(HHSIZE))
    )
  )

# from 01-station-distances.R
trips <- read_csv(file.path(output_dir, "w6_valid_user_trips.csv"))

dist_home <- read_csv(file.path(output_dir, "w6_home_user_distances.csv"))
dist_work <- read_csv(file.path(output_dir, "w6_work_user_distances.csv"))
dist_school <- read_csv(file.path(output_dir, "w6_school_user_distances.csv"))


# Preprocess ----
analysis_trips <- w6 %>%
  inner_join(trips %>% select(uniqueID), by = "uniqueID") %>%
  filter(REMORIGIN != REMDEST) %>%
  # home-based only: one end Home, the other Work or School
  filter(
    (REMORIGIN == "Home" & REMDEST %in% c("Work", "School")) |
      (REMDEST == "Home" & REMORIGIN %in% c("Work", "School"))
  )


## Process modes used besides REM ----

# What other modes besides the REM did you use during this trip?  (i.e., to travel to the REM station and from the final REM station to your destination)
# REMMODES.16., # [Walk to/from public transit or other mode]
# REMMODES.2., # [Bicycle]
# REMMODES.3., # [[Bikeshare (e.g. BIXI)]]
# REMMODES.7., # [Drive Personal Vehicle]
# REMMODES.8., # [Carshare (e.g. Communauto)]
# REMMODES.5., # [Private Carpool/Passenger]
# REMMODES.6., # [Taxi / Ridehailing (e.g. Uber, Lyft) ]
# REMMODES.9., # [Bus]
# REMMODES.10., # [Metro]
# REMMODES.12., # [Commuter train]
# REMMODES.17., # [Pie-IX BRT]
# REMMODES.18., # [Paratransit (e.g. bus or taxi)]
# REMMODES.other., # [Other]

other_walk <- c("Walk", "Walking", "Marche", "Marcher",
                "Marche jusqu’à l’université McGill",
                "Marche jusqu’à l’activité")

other_transit <- c("Exo train", "Exo Train", "train",
                   "We had to use a navette",
                   "Bus régionaux/interurbains",
                   "Autobus 400 Repentigny",
                   "Autobus vers Chambly")

other_car <- c("My car", "Car", "Lift",
               "Friend picked me up in his car",
               "Friend dropped me off at REM station using their car",
               "took a taxi because the REM didn't work at all :(",
               "Taxi collectif")

# treat the rest as "other"
other_modes <- setdiff(
  unique(analysis_trips$REMMODES.other.),
  c(other_walk, other_transit, other_car, NA_character_)
)

analysis_trips <- analysis_trips %>%
  mutate(
    is_walk = REMMODES.16. == "Yes" | REMMODES.other. %in% other_walk,
    is_bike = REMMODES.2. == "Yes" | REMMODES.3. == "Yes",
    is_car = REMMODES.7. == "Yes" | REMMODES.8. == "Yes" |
      REMMODES.5. == "Yes" | REMMODES.6. == "Yes" |
      REMMODES.other. %in% other_car,
    is_transit = REMMODES.9. == "Yes" | REMMODES.10. == "Yes" |
      REMMODES.12. == "Yes" | REMMODES.17. == "Yes" |
      REMMODES.18. == "Yes" | REMMODES.other. %in% other_transit,
    is_other = REMMODES.other. %in% other_modes
  ) %>%
  # NA on a mode column means the box was not ticked
  mutate(across(starts_with("is_"), ~ replace_na(.x, FALSE))) %>%
  filter(!is_other)

cat("  after dropping unassignable modes:", nrow(analysis_trips), "\n")

analysis_trips <- analysis_trips %>%
  mutate(
    n_modes = is_walk + is_bike + is_car + is_transit,
    mode_combo = pmap_chr(
      list(is_walk, is_bike, is_car, is_transit),
      ~ paste(c("Walk", "Bike", "Car", "Transit")[c(..1, ..2, ..3, ..4)],
              collapse = " + ")
    ),
    mode_combo = if_else(mode_combo == "", "(none recorded)", mode_combo),
    # track which activity is on the egress end
    act_type = case_when(REMORIGIN == "Home" ~ REMDEST,
                         REMDEST == "Home" ~ REMORIGIN)
  )


# Leg distances ----

# The access leg is the home end and the egress leg is the work or school end,
#   regardless of which the respondent reported as origin.
# Access is therefore
# always measured from home, which keeps the two legs comparable across trips

access <- bind_rows(
  analysis_trips %>% filter(REMORIGIN == "Home") %>%
    mutate(link_id = paste0(uniqueID, "-", REMACC)),
  analysis_trips %>% filter(REMDEST == "Home") %>%
    mutate(link_id = paste0(uniqueID, "-", REMEGRS))
) %>%
  left_join(dist_home %>% select(link_id, distance_m), by = "link_id") %>%
  transmute(uniqueID, access_dist_m = distance_m)

egress <- bind_rows(
  analysis_trips %>% filter(REMORIGIN == "Work") %>%
    mutate(link_id = paste0(uniqueID, "-", REMACC)) %>%
    left_join(dist_work %>% select(link_id, distance_m), by = "link_id"),
  analysis_trips %>% filter(REMORIGIN == "School") %>%
    mutate(link_id = paste0(uniqueID, "-", REMACC)) %>%
    left_join(dist_school %>% select(link_id, distance_m), by = "link_id"),
  analysis_trips %>% filter(REMDEST == "Work") %>%
    mutate(link_id = paste0(uniqueID, "-", REMEGRS)) %>%
    left_join(dist_work %>% select(link_id, distance_m), by = "link_id"),
  analysis_trips %>% filter(REMDEST == "School") %>%
    mutate(link_id = paste0(uniqueID, "-", REMEGRS)) %>%
    left_join(dist_school %>% select(link_id, distance_m), by = "link_id")
) %>%
  transmute(uniqueID, egress_dist_m = distance_m)

legs <- analysis_trips %>%
  left_join(access, by = "uniqueID") %>%
  left_join(egress, by = "uniqueID") %>%
  mutate(
    longer_leg = case_when(
      is.na(access_dist_m) & is.na(egress_dist_m) ~ NA_character_,
      is.na(egress_dist_m) ~ "acc",
      is.na(access_dist_m) ~ "egr",
      access_dist_m >= egress_dist_m ~ "acc",
      TRUE ~ "egr"
    )
  ) %>%
  filter(!is.na(longer_leg))

cat("  after dropping trips with both end distance being NA:", nrow(legs), "\n")


# Assign one mode to each leg ----
#   Mode priority: Car > Transit > Bike > Walk
#
# if there is car, car will be assigned to home leg
#   otherwise, if no car, use the longer leg for the higher priority mode
#
# Worked examples, 1 mode -> 4 modes:
#   Walk -> Walk / Walk
#   Bike -> Bike / Bike
#   Transit -> Transit / Transit
#   Car -> Car / Car
#   Walk + Transit -> Transit on longer, Walk on shorter
#   Walk + Bike -> Bike on longer, Walk on shorter
#   Walk + Car -> Car on home, Walk on the other
#   Bike + Transit -> Transit on longer, Bike on shorter
#   Car + Transit -> Car on home, Transit on the other
#   Bike + Car -> Car on home, Bike on the other
#   Walk + Bike + Transit -> Transit on longer, Bike on shorter (Walk dropped)
#   Walk + Car + Transit -> Car on home, Transit on other (Walk dropped)
#   Walk + Bike + Car + Transit -> Car on home, Transit on other (Walk, Bike dropped)

legs <- legs %>%
  mutate(
    access_mode = case_when(
      mode_combo == "Walk" ~ "Walk",
      mode_combo == "Bike" ~ "Bike",
      mode_combo == "Car" ~ "Car",
      mode_combo == "Transit" ~ "Transit",

      mode_combo == "Walk + Transit" ~ if_else(longer_leg == "acc", "Transit", "Walk"),
      mode_combo == "Walk + Bike" ~ if_else(longer_leg == "acc", "Bike", "Walk"),
      mode_combo == "Bike + Transit" ~ if_else(longer_leg == "acc", "Transit", "Bike"),
      mode_combo == "Walk + Bike + Transit" ~ if_else(longer_leg == "acc", "Transit", "Bike"),

      mode_combo == "Walk + Car" ~ "Car",
      mode_combo == "Car + Transit" ~ "Car",
      mode_combo == "Bike + Car" ~ "Car",
      mode_combo == "Walk + Car + Transit" ~ "Car",
      mode_combo == "Walk + Bike + Car + Transit" ~ "Car",

      TRUE ~ NA_character_
    ),
    egress_mode = case_when(
      mode_combo == "Walk" ~ "Walk",
      mode_combo == "Bike" ~ "Bike",
      mode_combo == "Car" ~ "Car",
      mode_combo == "Transit" ~ "Transit",

      mode_combo == "Walk + Transit" ~ if_else(longer_leg == "egr", "Transit", "Walk"),
      mode_combo == "Walk + Bike" ~ if_else(longer_leg == "egr", "Bike", "Walk"),
      mode_combo == "Bike + Transit" ~ if_else(longer_leg == "egr", "Transit", "Bike"),
      mode_combo == "Walk + Bike + Transit" ~ if_else(longer_leg == "egr", "Transit", "Bike"),

      mode_combo == "Walk + Car" ~ "Walk",
      mode_combo == "Car + Transit" ~ "Transit",
      mode_combo == "Bike + Car" ~ "Bike",
      mode_combo == "Walk + Car + Transit" ~ "Transit",
      mode_combo == "Walk + Bike + Car + Transit" ~ "Transit",

      TRUE ~ NA_character_
    )
  )

# sanity checks
legs %>%
  count(mode_combo, access_mode, egress_mode) %>%
  arrange(mode_combo)

# the 25 unique combinations reviewed manually
legs %>%
  count(mode_combo, longer_leg, access_mode, egress_mode) %>%
  arrange(mode_combo)

## Walking distance cap ----

# use 30 minutes walk as a limit (which is around 2.25km)
#   if only walk mode besides REM, the trip will be dropped if at least one > cap
#
# citation link:
# DOI:10.1680/muen.12.00048


walk_cap <- 2250

legs <- legs %>%
  filter(!(mode_combo == "Walk" &
             (access_dist_m > walk_cap | egress_dist_m > walk_cap)) %in% TRUE) %>%
  mutate(
    access_mode = case_when(
      mode_combo == "Walk + Transit" & access_mode == "Walk" & access_dist_m > walk_cap ~ "Transit",
      mode_combo == "Walk + Bike" & access_mode == "Walk" & access_dist_m > walk_cap ~ "Bike",
      mode_combo == "Walk + Car" & access_mode == "Walk" & access_dist_m > walk_cap ~ "Car",
      TRUE ~ access_mode
    ),
    egress_mode = case_when(
      mode_combo == "Walk + Transit" & egress_mode == "Walk" & egress_dist_m > walk_cap ~ "Transit",
      mode_combo == "Walk + Bike" & egress_mode == "Walk" & egress_dist_m > walk_cap ~ "Bike",
      mode_combo == "Walk + Car" & egress_mode == "Walk" & egress_dist_m > walk_cap ~ "Car",
      TRUE ~ egress_mode
    )
  )

cat("  after applying the walking cap:", nrow(legs), "\n")

# Should be zero
cat("Walk legs above the cap remaining:",
    sum((legs$access_mode == "Walk" & legs$access_dist_m > walk_cap) |
          (legs$egress_mode == "Walk" & legs$egress_dist_m > walk_cap),
        na.rm = TRUE), "\n")

# save for the next script
legs %>%
  select(uniqueID, act_type, mode_combo, n_modes, longer_leg,
         access_mode, access_dist_m, egress_mode, egress_dist_m,
         GENDER, approx_age, imputed_incomes, CARACCESS, HHSIZE) %>%
  write_excel_csv(file.path(output_dir, "w6_mode_assignments.csv"))