# -----------------------------------------------------------------------------
# 00_prepare_shared_data.R
#
# Builds the single de-identified table distributed with the paper,
# so that 03_distance_decay.R can be run without access to the restricted MMS data
#
# The table holds one row per leg: two rows per respondent, one for the access
# leg and one for the egress leg. It carries only the columns script 03 reads
#
# Not part of the analysis chain. Run once, after 02
#
# Code: Hongying Wu
# -----------------------------------------------------------------------------

# Packages ----
library(tidyverse)

input_dir <- "input"
output_dir <- "output"

# Read data ----
# from 02_mode_assignment.R
assignments <- read_csv(file.path(output_dir, "w6_mode_assignments.csv"),
                        show_col_types = FALSE)


# ID crosswalk ----

# uniqueID is replaced by a sequential number.
# Rows are shuffled first
#   so the numbering carries no information from the original file order.
# The seed makes the map reproducible
set.seed(1)

id_map <- tibble(uniqueID = unique(assignments$uniqueID)) %>%
  slice_sample(prop = 1) %>%
  mutate(new_id = sprintf("%04d", row_number()))

cat("Respondents:", nrow(id_map),
    "| duplicate new IDs:", sum(duplicated(id_map$new_id)), "\n")

# Kept privately so the shared table can be traced back
write_excel_csv(id_map, file.path(input_dir, "id_crosswalk.csv"))


# Long leg table ----

legs_shared <- bind_rows(
  assignments %>%
    transmute(uniqueID, trip_end = "Home", leg = "Access",
              mode = access_mode, distance_m = access_dist_m,
              GENDER, approx_age, imputed_incomes, CARACCESS, HHSIZE),
  assignments %>%
    transmute(uniqueID, trip_end = act_type, leg = "Egress",
              mode = egress_mode, distance_m = egress_dist_m,
              GENDER, approx_age, imputed_incomes, CARACCESS, HHSIZE)
) %>%
  left_join(id_map, by = "uniqueID") %>%
  mutate(uniqueID = new_id) %>%
  select(-new_id) %>%
  arrange(uniqueID, leg) %>%
  filter(!is.na(mode), !is.na(distance_m))


# Checks ----

# Untrimmed leg counts. Bike is still present here,
# so these are larger than the N reported in the paper
legs_shared %>% count(leg, mode)


# Data dictionary ----

dd <- tibble(
  Variable = c(
    "uniqueID", "trip_end", "leg", "mode", "distance_m",
    "GENDER", "approx_age", "imputed_incomes",
    "CARACCESS", "HHSIZE"
  ),
  Description = c(
    "Identifier for respondents. The two rows sharing an identifier are the two legs of one trip.",
    "The activity end of this leg. Home on every access leg, Work or School on every egress leg.",
    "Access is the leg between home and the boarding station. Egress is the leg between the alighting station and work or school.",
    "Feeding mode assigned to this leg. Walk, Bike, Transit or Car. Bike is excluded from the analysis because there are too few cases to fit.",
    "Network distance in meters from the trip end to the REM station, measured on the pedestrian network.",
    "Reported gender based on the question: How do you identify yourself?",
    "Approximate age in years, derived from the reported birth year.",
    "Household income category, imputed where not reported. Levels: under_30k, inc_30k_60k, inc_60k_90k, inc_90k_120k, inc_120k_150k, inc_150k_180k, over_180k.",
    "How many private automobiles do you have regular access to? Include only those owned, leased or borrowed on a long-term basis by you or someone else in your household and which you are permitted to drive. Do not include car-share, such as Communauto. 0 to 5.",
    "Number of people in the household. How many people are in your household, including yourself? 1 to 8."
  )
)

writexl::write_xlsx(
  list(
    data = legs_shared,
    data_dictionary = dd
  ),
  file.path(input_dir, "mms_w6_analysis.xlsx")
)
