# -----------------------------------------------------------------------------
# 03-distance-decay.R
#
# Fits distance decay curves to the access and egress legs of home-based REM
# trips, and produces the summary and sociodemographic tables reported in the paper
#
# Decay is modelled with a log-logistic function, 1 / (1 + (x / a)^b),
# fitted to the complementary cumulative distribution within each leg and mode
#
# Code: Hongying Wu
# -----------------------------------------------------------------------------

# Packages ----
library(tidyverse)
library(broom)

output_dir <- "output"
dir.create(output_dir, showWarnings = FALSE)

# Read data ----
# from 02-mode-assignment.R
assignments <- read_csv(file.path(output_dir, "w6_mode_assignments.csv"))


# Column and row order for every table and for the figure panels.
# Bike is dropped: too few to fit or report
mode_cols <- c("Walk", "Transit", "Car")
leg_rows <- c("Access", "Egress")


# Process ----
## One row per leg ----

# Each respondent contributes an access leg and an egress leg,
# convert the table into long format
legs_long <- bind_rows(
  assignments %>%
    transmute(uniqueID, leg = "Access",
              mode = access_mode, dist = access_dist_m,
              GENDER, approx_age, imputed_incomes, CARACCESS, HHSIZE),
  assignments %>%
    transmute(uniqueID, leg = "Egress",
              mode = egress_mode, dist = egress_dist_m,
              GENDER, approx_age, imputed_incomes, CARACCESS, HHSIZE)
) %>%
  filter(!is.na(mode), !is.na(dist))


## Trim ----

# The top 2% of each leg and mode is dropped.
#
# pct is the share of legs at least this far from the station.
# The first and last leg in each group are set to exactly 1 and 0
legs_long <- legs_long %>%
  filter(mode %in% mode_cols) %>%
  group_by(leg, mode) %>%
  filter(dist <= quantile(dist, 0.98)) %>%
  arrange(dist, .by_group = TRUE) %>%
  mutate(pct = 1 - (row_number() - 1) / (n() - 1),
         n_lab = n()) %>%
  ungroup() %>%
  mutate(leg = factor(leg, levels = leg_rows),
         mode = factor(mode, levels = mode_cols))

# Legs after trimming. These are the N reported in the paper
legs_long %>% count(leg, mode)


# Sociodemographic categories ----

# Each variable is recoded independently.
# A respondent who did not answer one variable still contributes to the others
legs_long <- legs_long %>%
  mutate(
    Gender = case_when(
      GENDER %in% c("Woman", "Man") ~ GENDER,
      TRUE ~ NA_character_
    ),
    Age = case_when(
      approx_age < 35 ~ "18-34",
      approx_age < 65 ~ "35-64",
      approx_age >= 65 ~ "65+",
      TRUE ~ NA_character_
    ),
    Income = case_when(
      imputed_incomes %in% c("under_30k", "inc_30k_60k") ~ "Less than 60K",
      imputed_incomes %in% c("inc_60k_90k", "inc_90k_120k") ~ "$60-120K",
      imputed_incomes %in% c("inc_120k_150k", "inc_150k_180k",
                             "over_180k") ~ "> $120k",
      TRUE ~ NA_character_
    ),
    Vehicles = case_when(
      CARACCESS == 0 ~ "0 cars",
      CARACCESS == 1 ~ "1 car",
      CARACCESS >= 2 ~ "2+ cars",
      TRUE ~ NA_character_
    ),
    `Household size` = case_when(
      HHSIZE == 1 ~ "1 person",
      HHSIZE == 2 ~ "2 people",
      HHSIZE == 3 ~ "3 people",
      HHSIZE == 4 ~ "4 people",
      HHSIZE >= 5 ~ "5+ people",
      TRUE ~ NA_character_
    )
  )

# Row order for the tables
var_levels <- c("Gender", "Age", "Income", "Vehicles", "Household size")
cat_levels <- c("Woman", "Man",
                "18-34", "35-64", "65+",
                "Less than 60K", "$60-120K", "> $120k",
                "0 cars", "1 car", "2+ cars",
                "1 person", "2 people", "3 people", "4 people", "5+ people")

# One row per leg per variable
socio_long <- legs_long %>%
  select(leg, mode, dist, all_of(var_levels)) %>%
  pivot_longer(all_of(var_levels),
               names_to = "Variable", values_to = "Category") %>%
  filter(!is.na(Category))

# N per category, reported for transparency
socio_long %>%
  count(leg, Variable, Category) %>%
  arrange(leg,
          factor(Variable, levels = var_levels),
          factor(Category, levels = cat_levels))


# Fitted curves ----

# One log-logistic fit per leg and mode,
# with alpha started at that panel's median distance
decay_models <- legs_long %>%
  group_by(leg, mode) %>%
  group_modify(~ tibble(
    fit = list(nls(pct ~ 1 / (1 + (dist / a)^b),
                   data = .x,
                   start = list(a = median(.x$dist), b = 2),
                   control = nls.control(maxiter = 500))),
    max_dist = max(.x$dist)
  )) %>%
  ungroup()

decay_pars <- decay_models %>%
  mutate(pars = map(fit, ~ tidy(.x) %>% select(term, estimate, std.error))) %>%
  select(leg, mode, pars) %>%
  unnest(pars)

decay_pars

decay_fits <- decay_models %>%
  mutate(pred = map2(fit, max_dist, ~ {
    nd <- data.frame(dist = seq(0, .y, length.out = 200))
    nd$pct <- predict(.x, newdata = nd)
    nd
  })) %>%
  select(leg, mode, pred) %>%
  unnest(pred)


# Visualization ----
## Theme ----

Theme <- theme(
  #Background color
  panel.background = element_rect(fill="transparent",color="transparent"),
  plot.background = element_rect(fill='transparent', color=NA), #transparent plot bg
  legend.background = element_rect(fill='transparent'), #transparent legend bg
  #Grid colors
  panel.grid.major = element_line(colour="black"),
  # remove the vertical grid lines
  panel.grid.major.x = element_blank() ,
  # explicitly set the horizontal lines (or they will disappear too)
  panel.grid.major.y = element_line(linewidth=.07, color="black" ),
  #Axes text size
  axis.text=element_text(colour="black",size = 8),
  #Change legend text color and size
  legend.text = element_text(colour="black", size=8),
  #Change legend keys size
  legend.key.size=unit(0.5,"cm"),
  #Remove Axis ticks
  axis.ticks=element_blank(),
  #Place legend at the bottom
  legend.position="bottom",
  #change distance between legend box and plot
  # legend.margin=margin(-15),
  legend.margin = margin(t = 1),
  #Change Margins around the plot (Top, bottom, right, left)
  # plot.margin=margin(t=0.3,r=0,b=0,l=0,"cm"),
  plot.margin = margin(t = 10, r = 10, b = 10, l = 10),
  #Change distance between y axis labels and the bar/column
  axis.text.y = element_text(margin = margin(r = 0)),
  #change distance between x axis labels and the bar/column
  axis.text.x = element_text(margin = margin(r = 0)),
  #change label background for facets
  strip.background = element_rect(
    color="transparent",fill="transparent", linewidth = 1.5, linetype="solid"),
  #change facet labels font
  strip.text.x = element_text(size = 12, color = "black", face = "bold"))

point_col <- "#5a978f"
line_col <- "#2d5d5f"

## Figure ----

# Mean and median reference lines.
#   median_gt_mean decides which label sits above the other
#   so the two do not overlap when they are close
decay_stats <- legs_long %>%
  group_by(leg, mode) %>%
  summarise(Median = median(dist), Mean = mean(dist), .groups = "drop") %>%
  pivot_longer(c(Median, Mean), names_to = "stat", values_to = "xint") %>%
  mutate(label = paste0(stat, " = ", scales::comma(round(xint)))) %>%
  group_by(leg, mode) %>%
  mutate(median_gt_mean = xint[stat == "Median"] > xint[stat == "Mean"]) %>%
  ungroup()

decay_n <- legs_long %>% distinct(leg, mode, n_lab)

p_dd <- ggplot(legs_long, aes(x = dist, y = pct)) +
  geom_point(color = point_col, alpha = 0.75, size = 1) +
  geom_line(data = decay_fits, aes(x = dist, y = pct, color = "Fitted line"),
            linewidth = 0.9) +
  scale_color_manual(values = c("Fitted line" = line_col), name = NULL) +
  geom_segment(data = decay_stats,
               aes(x = xint, xend = xint, y = 0, yend = 1),
               linetype = "dashed", color = line_col, linewidth = 0.4) +
  geom_text(data = filter(decay_stats, stat == "Median"),
            aes(x = xint, label = label,
                vjust = if_else(median_gt_mean, 1.3, -0.4)),
            y = 1, angle = 90, hjust = 1, size = 3, color = line_col) +
  geom_text(data = filter(decay_stats, stat == "Mean"),
            aes(x = xint, label = label,
                vjust = if_else(median_gt_mean, -0.4, 1.3)),
            y = 1, angle = 90, hjust = 1, size = 3, color = line_col) +
  geom_text(data = decay_n,
            aes(label = paste0("N = ", scales::comma(n_lab))),
            x = Inf, y = Inf, hjust = 1.1, vjust = 1,
            size = 3, color = "black", fontface = "bold") +
  facet_grid(leg ~ mode, scales = "free_x") +
  scale_y_continuous(labels = scales::percent, breaks = seq(0, 1, 0.1)) +
  scale_x_continuous(labels = scales::comma,
                     breaks = scales::breaks_pretty(n = 5)) +
  expand_limits(x = 0) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(x = "Network distance (meters)",
       y = "% of users at this distance or further") +
  Theme +
  theme(
    axis.title.x = element_text(margin = margin(t = 12)),
    strip.text = element_text(face = "plain")
  )

p_dd

ggsave(file.path(output_dir, "fig-distance-decay.jpeg"), p_dd,
       width = 12, height = 9, units = "in", dpi = 600, bg = "white")


# Summary tables ----

# Maximum is the longest leg after the 2% trim
summary_stats <- legs_long %>%
  group_by(leg, mode) %>%
  summarise(
    Mean = mean(dist),
    Median = median(dist),
    SD = sd(dist),
    `75th percentile` = quantile(dist, 0.75),
    `85th percentile` = quantile(dist, 0.85),
    Maximum = max(dist),
    N = n(),
    .groups = "drop"
  ) %>%
  pivot_longer(-c(leg, mode), names_to = "Statistic", values_to = "value") %>%
  mutate(value = if_else(
    Statistic == "N",
    formatC(value, format = "d", big.mark = ","),
    formatC(round(value), format = "d", big.mark = ","))) %>%
  pivot_wider(names_from = mode, values_from = value)

acc_summary <- summary_stats %>% filter(leg == "Access") %>% select(-leg)
egr_summary <- summary_stats %>% filter(leg == "Egress") %>% select(-leg)

acc_summary
egr_summary

write_csv(acc_summary, file.path(output_dir, "access_summary.csv"))
write_csv(egr_summary, file.path(output_dir, "egress_summary.csv"))


# Significance tests ----

# Each category is compared against the first category of its variable
ref_cat <- c("Woman", "18-34", "Less than 60K", "0 cars", "1 person")

# Pairwise t-tests within each leg, mode and variable
cat_sig <- socio_long %>%
  group_by(leg, mode, Variable) %>%
  group_modify(~ {
    if (n_distinct(.x$Category) < 2) {
      return(tibble(group1 = character(), group2 = character(),
                    p.value = numeric()))
    }
    tidy(pairwise.t.test(.x$dist, .x$Category, p.adjust.method = "holm"))
  }) %>%
  ungroup() %>%
  filter(group1 %in% ref_cat | group2 %in% ref_cat) %>%
  mutate(
    Category = if_else(group1 %in% ref_cat, group2, group1),
    sig = case_when(p.value < 0.001 ~ "***",
                    p.value < 0.01 ~ "**",
                    p.value < 0.05 ~ "*",
                    TRUE ~ "")
  ) %>%
  select(leg, mode, Variable, Category, sig, p.value)

cat_sig %>% filter(p.value < 0.05)

# Mean distance with the significance marker appended
table_sig <- socio_long %>%
  group_by(leg, mode, Variable, Category) %>%
  summarise(mean_dist = mean(dist), .groups = "drop") %>%
  left_join(cat_sig, by = c("leg", "mode", "Variable", "Category")) %>%
  mutate(
    sig = replace_na(sig, ""),
    val = paste0(formatC(round(mean_dist), format = "d", big.mark = ","), sig),
    Variable = factor(Variable, levels = var_levels),
    Category = factor(Category, levels = cat_levels),
    mode = factor(mode, levels = mode_cols)
  ) %>%
  select(leg, Variable, Category, mode, val) %>%
  arrange(leg, Variable, Category, mode) %>%
  pivot_wider(names_from = mode, values_from = val)

acc_by_group <- table_sig %>% filter(leg == "Access") %>% select(-leg)
egr_by_group <- table_sig %>% filter(leg == "Egress") %>% select(-leg)

acc_by_group
egr_by_group

write_csv(acc_by_group, file.path(output_dir, "access_by_group.csv"))
write_csv(egr_by_group, file.path(output_dir, "egress_by_group.csv"))
