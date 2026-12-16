###############################################################################
# Exploratory Analysis: GCAM-USA Energy and Water Flows
#
# Purpose:
# Explore state-level energy, water, and energy-water results across
# scenarios and time for IM3 / IWPR Task 1.2.
###############################################################################


# 0. Setup --------------------------------------------------------------------

# 0.1 Packages ----

# Un-comment and run the following lines if you do NOT have the necessary
# packages installed:
#install.packages("dplyr")
#install.packages("tidyr")
#install.packages("readr")
#install.packages("ggplot2")
#install.packages("arrow")
#install.packages("devtools")
#devtools::install_github("JGCRI/jgcricolors")
#devtools::install_github("JGCRI/gcamdata")
#devtools::install_github("JGCRI/rgcam")

# Load in libraries
library(arrow)    # reading parquet
library(dplyr)    # data manipulation
library(tidyr)    # reshaping data
library(ggplot2)  # plotting
library(maps)     # maps
library(readr)    # for writing out summaries (e.g. data dictionary)

# 0.2 Shared settings and helper functions ----

#source("./R/0_functions.R")

# 1. Load input data ----------------------------------------------------------

# Load in Energy Parquet Files
energy_df_L0 <- arrow::read_parquet("output/gcam_usa_energy_l0.parquet")
energy_df_L1 <- arrow::read_parquet("output/gcam_usa_energy_l1.parquet")
energy_df_L2 <- arrow::read_parquet("output/gcam_usa_energy_l2.parquet")
energy_df_L3 <- arrow::read_parquet("output/gcam_usa_energy_l3.parquet")
energy_nodes <- arrow::read_parquet("output/gcam_usa_energy_nodes.parquet")
energy_primary_rank <- arrow::read_parquet("output/gcam_usa_energy_primary_rank.parquet")
# Load in Energy-Water Parquet Files
energy_water_L1 <- arrow::read_parquet("output/gcam_usa_energy_water_l1.parquet")
energy_water_L2 <- arrow::read_parquet("output/gcam_usa_energy_water_l2.parquet")
energy_water_L3 <- arrow::read_parquet("output/gcam_usa_energy_water_l3.parquet")
energy_water_nodes <- arrow::read_parquet("output/gcam_usa_energy_water_nodes.parquet")
# Load in Water Parquet Files
water_df <- arrow::read_parquet("output/gcam_usa_water.parquet")

# 2. Energy analysis ----------------------------------------------------------

# View the Sources and Targets of each .parquet file
# Level 0
sources_L0 <- sort(unique(energy_df_L0$source))
targets_L0 <- sort(unique(energy_df_L0$target))
# Level 1
sources_L1 <- sort(unique(energy_df_L1$source))
targets_L1 <- sort(unique(energy_df_L1$target))
# Level 2
sources_L2 <- sort(unique(energy_df_L2$source))
targets_L2 <- sort(unique(energy_df_L2$target))
# Level 3
sources_L3 <- sort(unique(energy_df_L3$source))
targets_L3 <- sort(unique(energy_df_L3$target))

# 2.1 Process energy data ----

# 2.1.1. Electricity Generation ----
# 2.1.1.1 Electricity generation inputs ----
# 2.1.1.2 Electricity generation outputs ----
# 2.1.1.3 Electricity generation reliance on fossil fuel supplies ----
# 2.1.2. Industrial Energy Use ----



# 2.2 Visualize energy data ----
# 2.2.1. Electricity Generation ----
# 2.2.1.1 Electricity generation inputs ----
# 2.2.1.2 Electricity generation outputs ----
# 2.2.1.3 Electricity generation reliance on fossil fuel supplies ----
# 2.2.2. Industrial Energy Use ----

# 3. Water analysis -----------------------------------------------------------

# 3.1. Process water data ----

# 3.1.1. State-Level Water Source Archetypes ----
## Create state-archetypes based on water profiles for 2020, 2050, 2100
water_arch <- water_df %>%
  filter(level == 1) %>%
  select(-c("ssp", "rcp","level","color","units","diagram")) %>%
  filter(source == "Surface Water" | source == "Groundwater") %>%
  group_by(scenario, region, year, source) %>%
  summarize(
    value = sum(value, na.rm = TRUE),
    .groups = "drop"
  )
# Pivot to wide: columns for Surface Water and Groundwater
water_arch_wide <- water_arch %>%
  pivot_wider(
    names_from  = source,
    values_from = value,
    values_fill = 0  # if one source is missing, treat as 0
  )
# compute shares of SW vs GW
water_shares <- water_arch_wide %>%
  mutate(
    total = `Surface Water` + Groundwater,
    share_sw = if_else(total > 0, `Surface Water` / total, NA_real_),
    share_gw = if_else(total > 0, Groundwater      / total, NA_real_)
  ) %>%
  mutate(
    archetype = case_when(
      total == 0                               ~ "No water",          # optional
      dplyr::near(share_sw, 1)                ~ "100%SW",
      dplyr::near(share_gw, 1)                ~ "100%GW",
      share_sw > share_gw                     ~ "%SW>%GW",
      share_gw > share_sw                     ~ "%GW>%SW",
      TRUE                                    ~ "Tie"                 # rare edge case
    )
  )


# 3.1.2. Electricity Water Use ----
## Create water inputs for electricity water use df
water_for_elec <- water_df %>%
  filter(level == 1) %>%
  select(-c("ssp", "rcp","level","color","units","diagram")) %>%
  filter(target == "Electricity Water Use")

# 3.1.2.1. Gini-Simpson for Electricity Water Use ----

## Create Gini-Simpson Index
gini_simpson_elec_water <- water_for_elec %>%
  group_by(scenario, region, year) %>%
  mutate(total = sum(value, na.rm = TRUE),
         p = if_else(total > 0, value / total, NA_real_)) %>%
  summarize(
    R = n_distinct(source),
    gini_simpson = if_else(
      all(is.na(p)) | total[1] == 0,
      NA_real_,
      1 - sum(p^2, na.rm = TRUE)
    ),
    .groups = "drop"
  )
## Calculate Gini-Simpson Index change over the years
baseline_year_elec <- 2020  # change if needed

gs_delta_elec <- gini_simpson_elec_water %>%
  group_by(scenario, region) %>%
  mutate(
    gs_base = gini_simpson[year == baseline_year_elec][1],     # baseline GS
    gs_delta = gini_simpson - gs_base                     # ΔGS vs baseline
  ) %>%
  ungroup()

# 3.1.3. Industrial Water Use ----

## Create water inputs for industry water use df
water_for_ind <- water_df %>%
  filter(level == 1) %>%
  select(-c("ssp", "rcp","level","color","units","diagram")) %>%
  filter(target == "Industrial Water Use")

# 3.1.3.1. Gini-Simpson for Industrial Water Use ----

## Create Gini-Simpson Index
gini_simpson_ind_water <- water_for_ind %>%
  group_by(scenario, region, year) %>%
  mutate(total = sum(value, na.rm = TRUE),
         p = if_else(total > 0, value / total, NA_real_)) %>%
  summarize(
    R = n_distinct(source),
    gini_simpson = if_else(
      all(is.na(p)) | total[1] == 0,
      NA_real_,
      1 - sum(p^2, na.rm = TRUE)
    ),
    .groups = "drop"
  )
## Calculate Gini-Simpson Index change over the years
baseline_year_ind <- 2020  # change if needed

gs_delta_ind <- gini_simpson_elec_water %>%
  group_by(scenario, region) %>%
  mutate(
    gs_base = gini_simpson[year == baseline_year_ind][1],     # baseline GS
    gs_delta = gini_simpson - gs_base                     # ΔGS vs baseline
  ) %>%
  ungroup()

# 3.1.4. Agricultural Water Use ----

## Create water inputs for agricultural water use df
## Combine Irrigation + Livestock water use for diversity over sources
water_for_ag <- water_df %>%
  filter(level == 1) %>%
  select(-c("ssp", "rcp","level","color","units","diagram")) %>%
  filter(target %in% c("Irrigation Water Use",
                       "Livestock Water Use")) %>%
  group_by(scenario, region, year, source) %>%  # aggregate across ag targets per source
  summarize(
    value = sum(value, na.rm = TRUE), # value is now total water for ag per source
    .groups = "drop_last"
  )
# 3.1.4.1. Gini-Simpson for Agricultural Water Use ----

## Create Gini-Simpson Index for Agricultural Water Use
gini_simpson_ag_water <- water_for_ag %>%
  group_by(scenario, region, year) %>%
  mutate(
    total = sum(value, na.rm = TRUE),
    p     = if_else(total > 0, value / total, NA_real_)   # p is source share of regional water use for ag for a given year
  ) %>%
  summarize(
    R = n_distinct(source),
    gini_simpson = if_else(
      all(is.na(p)) | total[1] == 0,
      NA_real_,
      1 - sum(p^2, na.rm = TRUE)
    ),
    .groups = "drop"
  )

## Calculate Gini-Simpson Index change over the years for Ag
baseline_year_ag <- 2020

gs_delta_ag <- gini_simpson_ag_water %>%
  group_by(scenario, region) %>%
  mutate(
    gs_base = gini_simpson[year == baseline_year_ag][1],
    gs_delta = gini_simpson - gs_base
  ) %>%
  ungroup()


# 3.1.5. Domestic Water Use ----

## Create water inputs for domestic water use df
water_for_dom <- water_df %>%
  filter(level == 1) %>%
  select(-c("ssp", "rcp","level","color","units","diagram")) %>%
  filter(target == "Domestic Water Use")

# 3.1.5.1. Gini-Simpson for Domestic Water Use ----

## Create Gini-Simpson Index for Domestic Water Use
gini_simpson_dom_water <- water_for_dom %>%
  group_by(scenario, region, year) %>%
  mutate(
    total = sum(value, na.rm = TRUE),
    p     = if_else(total > 0, value / total, NA_real_)
  ) %>%
  summarize(
    R = n_distinct(source),
    gini_simpson = if_else(
      all(is.na(p)) | total[1] == 0,
      NA_real_,
      1 - sum(p^2, na.rm = TRUE)
    ),
    .groups = "drop"
  )

## Calculate Gini-Simpson Index change over the years for Domestic
baseline_year_dom <- 2020
gs_delta_dom <- gini_simpson_dom_water %>%
  group_by(scenario, region) %>%
  mutate(
    gs_base = gini_simpson[year == baseline_year_dom][1],
    gs_delta = gini_simpson - gs_base
  ) %>%
  ungroup()
# 3.1.6. Mining Water Use ----

## Create water inputs for mining water use df
water_for_mining <- water_df %>%
  filter(level == 1) %>%
  select(-c("ssp", "rcp","level","color","units","diagram")) %>%
  filter(target == "Mining Water Use")

# 3.1.6.1. Gini-Simpson for Mining Water Use ----

## Create Gini-Simpson Index for Mining Water Use
gini_simpson_mining_water <- water_for_mining %>%
  group_by(scenario, region, year) %>%
  mutate(
    total = sum(value, na.rm = TRUE),
    p     = if_else(total > 0, value / total, NA_real_)
  ) %>%
  summarize(
    R = n_distinct(source),
    gini_simpson = if_else(
      all(is.na(p)) | total[1] == 0,
      NA_real_,
      1 - sum(p^2, na.rm = TRUE)
    ),
    .groups = "drop"
  )

## Calculate Gini-Simpson Index change over the years for Mining
baseline_year_mining <- 2020
gs_delta_mining <- gini_simpson_mining_water %>%
  group_by(scenario, region) %>%
  mutate(
    gs_base = gini_simpson[year == baseline_year_mining][1],
    gs_delta = gini_simpson - gs_base
  ) %>%
  ungroup()
# 3.1.x. Sectoral Comparisons ----

gs_compare <- gini_simpson_elec_water %>%
  rename(gs_elec = gini_simpson) %>% select(-R) %>%
  left_join(gini_simpson_ind_water %>%
              rename(gs_ind = gini_simpson) %>% select(-R),
            by = join_by(scenario, region, year))%>%
  mutate(gs_diff = gs_ind - gs_elec) %>%
  filter(!is.na(gs_diff))   # <--- drop NA scenario rows

# 3.2. Visualize water data ----

# 3.2.1. Plots for State-Level Water Source Archetypes ----

# 3.2.1.1 3-year Plots for State-Level Water Source Archetypes ----
years_sel <- c(2020, 2050, 2100)
# all water archetypes
water_arch_types <- water_shares %>%
  filter(year %in% years_sel)
# regions where archetype is NOT constant across all scenarios & years
regions_varying <- water_arch_types %>%
  group_by(region) %>%
  summarize(
    n_arch = n_distinct(archetype[!is.na(archetype)]),
    .groups = "drop"
  ) %>%
  filter(n_arch > 1) %>%
  pull(region)

# Plot the 3 years, full:
ggplot(water_arch_types,
       aes(x = factor(year),
           y = region,
           fill = archetype)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_manual(
    values = c(
      "100%SW"  = "#1f78b4",
      "%SW>%GW" = "#a6cee3",
      "%GW>%SW" = "#cab2d6",
      "100%GW"  = "#6a3d9a",
      "No water" = "grey90",
      "Tie"     = "orange"
    )
  ) +
  labs(
    title = "Water source archetypes by state, scenario, and year",
    x = "Year",
    y = "State (region)",
    fill = "Archetype"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6)
  )
# varying water archetypes
# creating a refined dataset for changing regions
water_arch_types_varying <- water_arch_types %>%
  filter(region %in% regions_varying)
# plot the 3 years, varying
ggplot(water_arch_types_varying,
       aes(x = factor(year),
           y = region,
           fill = archetype)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_manual(
    values = c(
      "100%SW"  = "#1f78b4",
      "%SW>%GW" = "#a6cee3",
      "%GW>%SW" = "#cab2d6",
      "100%GW"  = "#6a3d9a",
      "No water" = "grey90",
      "Tie"     = "orange"
    )
  ) +
  labs(
    title = "Water source archetypes (only states that change) by state, scenario, and year",
    x = "Year",
    y = "State (region)",
    fill = "Archetype"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6)
  )
#  Custom Grouping of Changing Water Source Archetypes
preferred_order <- c(
  "FL", "OK", "TX", "SD", "ND", "NE", "KS", "MT", "MN", "IA",
  "CA", "MS", "LA", "AR", "AZ"
)
all_regions <- sort(unique(water_arch_types_varying$region))
region_levels <- c(
  preferred_order,
  setdiff(all_regions, preferred_order)  # all other states, in alpha order
)
water_arch_types_varying_ordered <- water_arch_types_varying %>%
  mutate(
    region = factor(region, levels = region_levels)
  )

ggplot(water_arch_types_varying_ordered,
       aes(x = factor(year),
           y = region,
           fill = archetype)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_manual(
    values = c(
      "100%SW"  = "#1f78b4",  # blue
      "%SW>%GW" = "#a6cee3",  # light blue
      "%GW>%SW" = "#cab2d6",  # light purple
      "100%GW"  = "#6a3d9a",  # dark purple
      "No water" = "grey90",
      "Tie"     = "orange"
    )
  ) +
  labs(
    title = "Water source archetypes (only states that change), ordered by custom groups",
    x = "Year",
    y = "State (region)",
    fill = "Archetype"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6)
  )

# 3.2.1.2. All-year Plots for State-Level Water Source Archetypes ----
## Note: The Above Method missies out on archetype changes beyond the selected
## years. Notice that there are a lot more regions that change over time
regions_varying_full <- water_shares %>%
  group_by(region) %>%
  summarize(
    n_arch = n_distinct(archetype[!is.na(archetype)]),
    .groups = "drop"
  ) %>%
  filter(n_arch > 1) %>%
  pull(region)

# varying water archetypes
# creating a refined dataset for changing regions
water_arch_types_varying_full <- water_shares %>%
  filter(region %in% regions_varying_full)
# plot all years, varying
ggplot(water_arch_types_varying_full,
       aes(x = factor(year),
           y = region,
           fill = archetype)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_manual(
    values = c(
      "100%SW"  = "#1f78b4",
      "%SW>%GW" = "#a6cee3",
      "%GW>%SW" = "#cab2d6",
      "100%GW"  = "#6a3d9a",
      "No water" = "grey90",
      "Tie"     = "orange"
    )
  ) +
  labs(
    title = "Water source archetypes (only states that change) by state, scenario, and year",
    x = "Year",
    y = "State (region)",
    fill = "Archetype"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6)
  )

## Based on this(^) there are 4 possible archetype mixes:
# 1. (Dark Blue & Light Blue) or 100%SW and SW%>GW%
# 2. (Light Blue & Light Purple) or SW%>GW% and GW%>SW%
# 3. (All three) 100%SW and SW%>GW% and GW%>SW%
# 4. (Dark Blue & Light Purple) 100%SW and GW%>SW%
# Of these, only 1 & 2 are likely to occur, and we could see #3, almost never #4
# but to be robust, let's tag them all, and then isolate by tag and plot.

# water_arch_types_varying_full already restricted to regions with n_arch > 1
# create a "tagging" df
region_archetypes <- water_arch_types_varying_full %>%
  group_by(region) %>%
  summarize(
    has_100SW    = any(archetype == "100%SW",   na.rm = TRUE),
    has_SW_gt_GW = any(archetype == "%SW>%GW",  na.rm = TRUE),
    has_GW_gt_SW = any(archetype == "%GW>%SW",  na.rm = TRUE),
    .groups      = "drop"
  ) %>%
  mutate(
    bucket = case_when(
      # #1: some dark blue (100%SW) & light blue (%SW>%GW), but no purple
      has_100SW    & has_SW_gt_GW & !has_GW_gt_SW ~ "bucket1_SW_and_SW>GW",
      # #2: light blue and purple (%SW>%GW and %GW>%SW), but no 100%SW
      !has_100SW   & has_SW_gt_GW & has_GW_gt_SW  ~ "bucket2_SW>GW_and_GW>SW",
      # #3: combination of all three (100%SW, %SW>%GW, %GW>%SW)
      has_100SW    & has_SW_gt_GW & has_GW_gt_SW  ~ "bucket3_all_three",
      # #4: dark blue and purple (100%SW and %GW>%SW), but no %SW>%GW
      has_100SW    & !has_SW_gt_GW & has_GW_gt_SW ~ "bucket4_100SW_and_GW>SW",
      TRUE                                          ~ "other"
    )
  )
# Quick check for how many in each bucket
table(region_archetypes$bucket)

# Make a plotting function:
plot_archetypes_bucket <- function(bucket_id, title_suffix = "") {
  # regions in this bucket
  regs <- region_archetypes %>%
    filter(bucket == bucket_id) %>%
    pull(region)

  df_bucket <- water_arch_types_varying_full %>%
    filter(region %in% regs)

  if (nrow(df_bucket) == 0) {
    message("No regions in ", bucket_id, " — skipping plot.")
    return(invisible(NULL))
  }

  ggplot(df_bucket,
         aes(x = factor(year),
             y = region,
             fill = archetype)) +
    geom_tile(color = "grey80") +
    facet_wrap(~ scenario) +
    scale_fill_manual(
      values = c(
        "100%SW"  = "#1f78b4",
        "%SW>%GW" = "#a6cee3",
        "%GW>%SW" = "#cab2d6",
        "100%GW"  = "#6a3d9a",
        "No water" = "grey90",
        "Tie"     = "orange"
      )
    ) +
    labs(
      title = paste0(
        "Water source archetypes (states with ",
        title_suffix
      ),
      x = "Year",
      y = "State (region)",
      fill = "Archetype"
    ) +
    theme_minimal() +
    theme(
      axis.text.y = element_text(size = 6)
    )
}
# Generate the plots for each bucket using the function:
plot_archetypes_bucket("bucket1_SW_and_SW>GW",
                             title_suffix = "100%SW & %SW>%GW only)")
plot_archetypes_bucket("bucket2_SW>GW_and_GW>SW",
                             title_suffix = "%SW>%GW & %GW>%SW only)")
plot_archetypes_bucket("bucket3_all_three",
                             title_suffix = "100%SW, %SW>%GW, %GW>%SW)")
plot_archetypes_bucket("bucket4_100SW_and_GW>SW",
                             title_suffix = "- 100%SW & %GW>%SW (if any)")

# Now make a plot to display unchanging archetypes
# First get a list of regions that never change
regions_unvarying_full <- water_shares %>%
  group_by(region) %>%
  summarize(
    n_arch = n_distinct(archetype[!is.na(archetype)]),
    .groups = "drop"
  ) %>%
  filter(n_arch == 1) %>%
  pull(region)
# Next, filter by those regions:
water_arch_types_unvarying_full <- water_shares %>%
  filter(region %in% regions_unvarying_full) %>%
  filter(scenario == "rcp45hotter_ssp3") %>% # can pick any scenario doesn't matter
  filter(year == 2020) %>% # can pick any year doesn't matter
  select(-c("scenario"))
# Create a plot for the unchanging archetypes
ggplot(water_arch_types_unvarying_full,
       aes(x = factor(year),
           y = region,
           fill = archetype)) +
  geom_tile(color = "grey80") +
  scale_fill_manual(
    values = c(
      "100%SW"  = "#1f78b4",
      "%SW>%GW" = "#a6cee3",
      "%GW>%SW" = "#cab2d6",
      "100%GW"  = "#6a3d9a",
      "No water" = "grey90",
      "Tie"     = "orange"
    )
  ) +
  labs(
    title = "Water source archetypes (only states that don't change)",
    x = "Year",
    y = "State (region)",
    fill = "Archetype"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6)
  ) # just crop out the bottom of the figure



# 3.2.2. Plots for Electricity Water use ----

# 3.2.2.1. Elec - State Maps of Gini-Simpson Index for 2020 ----

# Filter to 2020 Gini-Simpson(GS)
gs_2020_elec <- gini_simpson_elec_water %>%
  filter(year == 2020)

state_lookup <- data.frame(
  region     = state.abb,
  state_name = tolower(state.name),
  stringsAsFactors = FALSE
)
#add state names for mapping
gs_2020_elec_named <- gs_2020_elec %>%
  left_join(state_lookup, by = "region")

# Base US Map
# TODO: Consider improving map from "maps" to "sf" lib and use better projections
us_map <- map_data("state") %>%
  rename(state_name = region)

# Join gs data with map data
map_df_2020_elec <- us_map %>%
  left_join(gs_2020_elec_named,
            by = "state_name",
            relationship = "many-to-many") %>%
  filter(!is.na(scenario))   # <--- drop NA scenario rows

#Plot with 2x2 facets:
ggplot(map_df_2020_elec,
       aes(x = long, y = lat, group = group)) +
  geom_polygon(aes(fill = gini_simpson),
               color = "white", size = 0.2) +
  coord_fixed(1.3) +
  scale_fill_viridis_c(
    option   = "C",
    na.value = "grey90",
    name     = "Gini–Simpson"
  ) +
  facet_wrap(~ scenario, ncol = 2) +  # 2x2 layout
  labs(
    title = "Diversity of electricity water use sources (Gini–Simpson), 2020",
    x = NULL,
    y = NULL
  ) +
  theme_void() +
  theme(
    legend.position = "right",
    strip.text      = element_text(size = 9),
    plot.title      = element_text(hjust = 0.5)
  )
# All the scenarios look VERY similar with their Gini-Values, we should check if they differ
gs_spread_elec <- gini_simpson_elec_water %>%
  group_by(region, year) %>%
  summarize(
    min_gs = min(gini_simpson, na.rm = TRUE),
    max_gs = max(gini_simpson, na.rm = TRUE),
    range_gs = max_gs - min_gs,
    sd_gs    = sd(gini_simpson, na.rm = TRUE),
    .groups  = "drop"
  )
# Overall summary of how big the differences are
summary(gs_spread_elec$range_gs)
summary(gs_spread_elec$sd_gs)
# MAX variance across scenarios AND years
gs_spread_elec_sum <- gini_simpson_elec_water %>%
  group_by(region) %>%
  summarize(
    min_gs = min(gini_simpson, na.rm = TRUE),
    max_gs = max(gini_simpson, na.rm = TRUE),
    range_gs = max_gs - min_gs,
    sd_gs    = sd(gini_simpson, na.rm = TRUE),
    .groups  = "drop"
  )
# If we look at a G.S. map (us state map), what is the MAX a given value could be
# off by

# Scenario differences at a snapshot year
year_sel <- 2020

gs_spread_elec_year <- gini_simpson_elec_water %>%
  filter(year == year_sel) %>%
  group_by(region) %>%
  summarize(
    min_gs   = min(gini_simpson, na.rm = TRUE),
    max_gs   = max(gini_simpson, na.rm = TRUE),
    range_gs = max_gs - min_gs,
    sd_gs    = sd(gini_simpson, na.rm = TRUE),
    .groups  = "drop"
  ) %>%
  arrange(desc(range_gs))
#head(gs_spread_elec_year, 20)
# Plot this:
ggplot(gs_spread_elec_year,
       aes(x = reorder(region, range_gs),
           y = range_gs)) +
  geom_col() +
  coord_flip() +
  labs(
    title = paste("Scenario spread in Gini–Simpson by state, year", year_sel),
    x = "State (region)",
    y = "Range of GS across scenarios"
  ) +
  theme_minimal()

# 3.2.2.2. Elec - Heat Maps of Gini-Simpson Index 2020 to 2100 -------

## Standard G.S.I. value heatmap
ggplot(gini_simpson_elec_water,
       aes(x = year,
           y = region,
           fill = gini_simpson)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_viridis_c(
    option   = "C",
    na.value = "grey90",
    name     = "Gini–Simpson"
  ) +
  labs(
    title = "Electricity water use-source diversity (Gini–Simpson)\nby state, year, and scenario",
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    strip.text  = element_text(size = 9),
    plot.title  = element_text(hjust = 0.5)
  )

## Delta G.S.I (change in gs relative to first year)
ggplot(gs_delta_elec,
       aes(x = year,
           y = region,
           fill = gs_delta)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_gradient2(
    low      = "#b2182b",  # negative (less diverse)
    mid      = "white",
    high     = "#2166ac",  # positive (more diverse)
    midpoint = 0,
    na.value = "grey90",
    name     = paste0("Δ Gini–Simpson\nvs ", baseline_year_elec)
  ) +
  labs(
    title = paste("Change in electricity water use-source diversity (Δ Gini–Simpson)\n",
                  "relative to", baseline_year_elec),
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    strip.text  = element_text(size = 9),
    plot.title  = element_text(hjust = 0.5)
  )

## Non-zero Delta G.S.I.
# Find the regions that actualy have a non-zero delta
regions_varying_gs <- gs_delta_elec %>%
  summarize(
    any_change = any(!is.na(gs_delta) & gs_delta != 0),
    .by = region
  ) %>%
  filter(any_change) %>%
  pull(region)
# filter heat maps to those non-zero regions
gs_delta_elec_heat_varying <- gs_delta_elec %>%
  filter(region %in% regions_varying_gs)
# plot
ggplot(gs_delta_elec_heat_varying,
       aes(x = year,
           y = region,
           fill = gs_delta)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_gradient2(
    low      = "#b2182b",
    mid      = "white",
    high     = "#2166ac",
    midpoint = 0,
    na.value = "grey90",
    name     = paste0("Δ Gini–Simpson\nvs ", baseline_year_elec)
  ) +
  labs(
    title = paste("Change in electricity water use-source diversity (Δ Gini–Simpson)\n",
                  "relative to", baseline_year_elec,
                  "(only states with non-zero change)"),
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    strip.text  = element_text(size = 9),
    plot.title  = element_text(hjust = 0.5)
  )

# 3.2.3. Plots for Industrial Water use ----

# 3.2.3.1. Ind - State Maps of Gini-Simpson Index for 2020 ----

# Filter to 2020 Gini-Simpson(GS)
gs_2020_ind <- gini_simpson_ind_water %>%
  filter(year == 2020)

state_lookup <- data.frame(
  region     = state.abb,
  state_name = tolower(state.name),
  stringsAsFactors = FALSE
)
#add state names for mapping
gs_2020_ind_named <- gs_2020_ind %>%
  left_join(state_lookup, by = "region")

# Base US Map
# TODO: Consider improving map from "maps" to "sf" lib and use better projections
us_map <- map_data("state") %>%
  rename(state_name = region)

# Join gs data with map data
map_df_2020_ind <- us_map %>%
  left_join(gs_2020_ind_named,
            by = "state_name",
            relationship = "many-to-many") %>%
  filter(!is.na(scenario))   # <--- drop NA scenario rows

#Plot with 2x2 facets:
ggplot(map_df_2020_ind,
       aes(x = long, y = lat, group = group)) +
  geom_polygon(aes(fill = gini_simpson),
               color = "white", size = 0.2) +
  coord_fixed(1.3) +
  scale_fill_viridis_c(
    option   = "C",
    na.value = "grey90",
    name     = "Gini–Simpson"
  ) +
  facet_wrap(~ scenario, ncol = 2) +  # 2x2 layout
  labs(
    title = "Diversity of industrial water use sources (Gini–Simpson), 2020",
    x = NULL,
    y = NULL
  ) +
  theme_void() +
  theme(
    legend.position = "right",
    strip.text      = element_text(size = 9),
    plot.title      = element_text(hjust = 0.5)
  )
# All the scenarios look VERY similar with their Gini-Values, we should check if they differ
gs_spread_ind <- gini_simpson_ind_water %>%
  group_by(region, year) %>%
  summarize(
    min_gs = min(gini_simpson, na.rm = TRUE),
    max_gs = max(gini_simpson, na.rm = TRUE),
    range_gs = max_gs - min_gs,
    sd_gs    = sd(gini_simpson, na.rm = TRUE),
    .groups  = "drop"
  )
# Overall summary of how big the differences are
summary(gs_spread_ind$range_gs)
summary(gs_spread_ind$sd_gs)
# MAX variance across scenarios AND years
gs_spread_ind_sum <- gini_simpson_ind_water %>%
  group_by(region) %>%
  summarize(
    min_gs = min(gini_simpson, na.rm = TRUE),
    max_gs = max(gini_simpson, na.rm = TRUE),
    range_gs = max_gs - min_gs,
    sd_gs    = sd(gini_simpson, na.rm = TRUE),
    .groups  = "drop"
  )
# Scenario differences at a snapshot year
year_sel <- 2020

gs_spread_ind_year <- gini_simpson_ind_water %>%
  filter(year == year_sel) %>%
  group_by(region) %>%
  summarize(
    min_gs   = min(gini_simpson, na.rm = TRUE),
    max_gs   = max(gini_simpson, na.rm = TRUE),
    range_gs = max_gs - min_gs,
    sd_gs    = sd(gini_simpson, na.rm = TRUE),
    .groups  = "drop"
  ) %>%
  arrange(desc(range_gs))
#head(gs_spread_ind_year, 20)
# Plot this:
ggplot(gs_spread_ind_year,
       aes(x = reorder(region, range_gs),
           y = range_gs)) +
  geom_col() +
  coord_flip() +
  labs(
    title = paste("Scenario spread in Gini–Simpson by state, year", year_sel),
    x = "State (region)",
    y = "Range of GS across scenarios"
  ) +
  theme_minimal()

# 3.2.3.2. Ind - Heat Maps of Gini-Simpson Index 2020 to 2100 -------

## Standard G.S.I. value heatmap
ggplot(gini_simpson_ind_water,
       aes(x = year,
           y = region,
           fill = gini_simpson)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_viridis_c(
    option   = "C",
    na.value = "grey90",
    name     = "Gini–Simpson"
  ) +
  labs(
    title = "Industrial water use-source diversity (Gini–Simpson)\nby state, year, and scenario",
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    strip.text  = element_text(size = 9),
    plot.title  = element_text(hjust = 0.5)
  )

## Delta G.S.I (change in gs relative to first year)
ggplot(gs_delta_ind,
       aes(x = year,
           y = region,
           fill = gs_delta)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_gradient2(
    low      = "#b2182b",  # negative (less diverse)
    mid      = "white",
    high     = "#2166ac",  # positive (more diverse)
    midpoint = 0,
    na.value = "grey90",
    name     = paste0("Δ Gini–Simpson\nvs ", baseline_year_ind)
  ) +
  labs(
    title = paste("Change in Industrial water use-source diversity (Δ Gini–Simpson)\n",
                  "relative to", baseline_year_ind),
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    strip.text  = element_text(size = 9),
    plot.title  = element_text(hjust = 0.5)
  )

## Non-zero Delta G.S.I.
# Find the regions that actualy have a non-zero delta
regions_varying_gs <- gs_delta_ind %>%
  summarize(
    any_change = any(!is.na(gs_delta) & gs_delta != 0),
    .by = region
  ) %>%
  filter(any_change) %>%
  pull(region)
# filter heat maps to those non-zero regions
gs_delta_ind_heat_varying <- gs_delta_ind %>%
  filter(region %in% regions_varying_gs)
# plot
ggplot(gs_delta_ind_heat_varying,
       aes(x = year,
           y = region,
           fill = gs_delta)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_gradient2(
    low      = "#b2182b",
    mid      = "white",
    high     = "#2166ac",
    midpoint = 0,
    na.value = "grey90",
    name     = paste0("Δ Gini–Simpson\nvs ", baseline_year_ind)
  ) +
  labs(
    title = paste("Change in industrial water use-source diversity (Δ Gini–Simpson)\n",
                  "relative to", baseline_year_ind,
                  "(only states with non-zero change)"),
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    strip.text  = element_text(size = 9),
    plot.title  = element_text(hjust = 0.5)
  )

# 3.2.4. Plots for Agricultural Water use ----

# 3.2.4.1. Ag - State Maps of Gini-Simpson Index for 2020 ----

# Filter to 2020 Gini-Simpson(GS) for Agriculture
gs_2020_ag <- gini_simpson_ag_water %>%
  filter(year == 2020)

state_lookup <- data.frame(
  region     = state.abb,
  state_name = tolower(state.name),
  stringsAsFactors = FALSE
)

# add state names for mapping
gs_2020_ag_named <- gs_2020_ag %>%
  left_join(state_lookup, by = "region")

# Base US Map
# TODO: Consider improving map from "maps" to "sf" lib and use better projections
us_map <- map_data("state") %>%
  rename(state_name = region)

# Join gs data with map data
map_df_2020_ag <- us_map %>%
  left_join(gs_2020_ag_named,
            by = "state_name",
            relationship = "many-to-many") %>%
  filter(!is.na(scenario))

# Plot with 2x2 facets:
ggplot(map_df_2020_ag,
       aes(x = long, y = lat, group = group)) +
  geom_polygon(aes(fill = gini_simpson),
               color = "white", size = 0.2) +
  coord_fixed(1.3) +
  scale_fill_viridis_c(
    option   = "C",
    na.value = "grey90",
    name     = "Gini–Simpson"
  ) +
  facet_wrap(~ scenario, ncol = 2) +
  labs(
    title = "Diversity of agricultural water use sources (Gini–Simpson), 2020",
    x = NULL,
    y = NULL
  ) +
  theme_void() +
  theme(
    legend.position = "right",
    strip.text      = element_text(size = 9),
    plot.title      = element_text(hjust = 0.5)
  )
# All the scenarios look VERY similar with their Gini-Values, we should check if they differ
gs_spread_ag <- gini_simpson_ag_water %>%
  group_by(region, year) %>%
  summarize(
    min_gs = min(gini_simpson, na.rm = TRUE),
    max_gs = max(gini_simpson, na.rm = TRUE),
    range_gs = max_gs - min_gs,
    sd_gs    = sd(gini_simpson, na.rm = TRUE),
    .groups  = "drop"
  )
# Overall summary of how big the differences are
summary(gs_spread_ag$range_gs)
summary(gs_spread_ag$sd_gs)
# MAX variance across scenarios AND years
gs_spread_ag_sum <- gini_simpson_ag_water %>%
  group_by(region) %>%
  summarize(
    min_gs = min(gini_simpson, na.rm = TRUE),
    max_gs = max(gini_simpson, na.rm = TRUE),
    range_gs = max_gs - min_gs,
    sd_gs    = sd(gini_simpson, na.rm = TRUE),
    .groups  = "drop"
  )
# Scenario differences at a snapshot year
year_sel <- 2090

gs_spread_ag_year <- gini_simpson_ag_water %>%
  filter(year == year_sel) %>%
  group_by(region) %>%
  summarize(
    min_gs   = min(gini_simpson, na.rm = TRUE),
    max_gs   = max(gini_simpson, na.rm = TRUE),
    range_gs = max_gs - min_gs,
    sd_gs    = sd(gini_simpson, na.rm = TRUE),
    .groups  = "drop"
  ) %>%
  arrange(desc(range_gs))
#head(gs_spread_ind_year, 20)
# Plot this:
ggplot(gs_spread_ag_year,
       aes(x = reorder(region, range_gs),
           y = range_gs)) +
  geom_col() +
  coord_flip() +
  labs(
    title = paste("Scenario spread in Gini–Simpson by state, year", year_sel),
    x = "State (region)",
    y = "Range of GS across scenarios"
  ) +
  theme_minimal()

# 3.2.4.2. Ag - Heat Maps of Gini-Simpson Index 2020 to 2100 -------

## Standard G.S.I. value heatmap for Agriculture
ggplot(gini_simpson_ag_water,
       aes(x = year,
           y = region,
           fill = gini_simpson)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_viridis_c(
    option   = "C",
    na.value = "grey90",
    name     = "Gini–Simpson"
  ) +
  labs(
    title = "Agricultural water use-source diversity (Gini–Simpson)\nby state, year, and scenario",
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    strip.text  = element_text(size = 9),
    plot.title  = element_text(hjust = 0.5)
  )

## Delta G.S.I (change in gs relative to first year) for Agriculture
ggplot(gs_delta_ag,
       aes(x = year,
           y = region,
           fill = gs_delta)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_gradient2(
    low      = "#b2182b",  # negative (less diverse)
    mid      = "white",
    high     = "#2166ac",  # positive (more diverse)
    midpoint = 0,
    na.value = "grey90",
    name     = paste0("Δ Gini–Simpson\nvs ", baseline_year_ag)
  ) +
  labs(
    title = paste("Change in agricultural water use-source diversity (Δ Gini–Simpson)\n",
                  "relative to", baseline_year_ag),
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    strip.text  = element_text(size = 9),
    plot.title  = element_text(hjust = 0.5)
  )

## Non-zero Delta G.S.I for Agriculture

# Find the regions that actually have a non-zero delta
regions_varying_gs_ag <- gs_delta_ag %>%
  summarize(
    any_change = any(!is.na(gs_delta) & gs_delta != 0),
    .by = region
  ) %>%
  filter(any_change) %>%
  pull(region)

# filter heat maps to those non-zero regions
gs_delta_ag_heat_varying <- gs_delta_ag %>%
  filter(region %in% regions_varying_gs_ag)

# plot
ggplot(gs_delta_ag_heat_varying,
       aes(x = year,
           y = region,
           fill = gs_delta)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_gradient2(
    low      = "#b2182b",
    mid      = "white",
    high     = "#2166ac",
    midpoint = 0,
    na.value = "grey90",
    name     = paste0("Δ Gini–Simpson\nvs ", baseline_year_ag)
  ) +
  labs(
    title = paste("Change in agricultural water use-source diversity (Δ Gini–Simpson)\n",
                  "relative to", baseline_year_ag,
                  "(only states with non-zero change)"),
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    strip.text  = element_text(size = 9),
    plot.title  = element_text(hjust = 0.5)
  )

# 3.2.5. Plots for Domestic Water use ----

# 3.2.5.1. Dom - State Maps of Gini-Simpson Index for 2020 ----

# Filter to 2020 Gini-Simpson(GS) for Domestic
gs_2020_dom <- gini_simpson_dom_water %>%
  filter(year == 2020)

state_lookup <- data.frame(
  region     = state.abb,
  state_name = tolower(state.name),
  stringsAsFactors = FALSE
)

# add state names for mapping
gs_2020_dom_named <- gs_2020_dom %>%
  left_join(state_lookup, by = "region")

# Base US Map
# TODO: Consider improving map from "maps" to "sf" lib and use better projections
us_map <- map_data("state") %>%
  rename(state_name = region)

# Join gs data with map data
map_df_2020_dom <- us_map %>%
  left_join(gs_2020_dom_named,
            by = "state_name",
            relationship = "many-to-many") %>%
  filter(!is.na(scenario))

# Plot with 2x2 facets:
ggplot(map_df_2020_dom,
       aes(x = long, y = lat, group = group)) +
  geom_polygon(aes(fill = gini_simpson),
               color = "white", size = 0.2) +
  coord_fixed(1.3) +
  scale_fill_viridis_c(
    option   = "C",
    na.value = "grey90",
    name     = "Gini–Simpson"
  ) +
  facet_wrap(~ scenario, ncol = 2) +
  labs(
    title = "Diversity of domestic water use sources (Gini–Simpson), 2020",
    x = NULL,
    y = NULL
  ) +
  theme_void() +
  theme(
    legend.position = "right",
    strip.text      = element_text(size = 9),
    plot.title      = element_text(hjust = 0.5)
  )

# All the scenarios look VERY similar with their Gini-Values, we should check if they differ
gs_spread_dom <- gini_simpson_dom_water %>%
  group_by(region, year) %>%
  summarize(
    min_gs   = min(gini_simpson, na.rm = TRUE),
    max_gs   = max(gini_simpson, na.rm = TRUE),
    range_gs = max_gs - min_gs,
    sd_gs    = sd(gini_simpson, na.rm = TRUE),
    .groups  = "drop"
  )

# Overall summary of how big the differences are
summary(gs_spread_dom$range_gs)
summary(gs_spread_dom$sd_gs)

# MAX variance across scenarios AND years
gs_spread_dom_sum <- gini_simpson_dom_water %>%
  group_by(region) %>%
  summarize(
    min_gs   = min(gini_simpson, na.rm = TRUE),
    max_gs   = max(gini_simpson, na.rm = TRUE),
    range_gs = max_gs - min_gs,
    sd_gs    = sd(gini_simpson, na.rm = TRUE),
    .groups  = "drop"
  )

# Scenario differences at a snapshot year
year_sel_dom <- 2020
gs_spread_dom_year <- gini_simpson_dom_water %>%
  filter(year == year_sel_dom) %>%
  group_by(region) %>%
  summarize(
    min_gs   = min(gini_simpson, na.rm = TRUE),
    max_gs   = max(gini_simpson, na.rm = TRUE),
    range_gs = max_gs - min_gs,
    sd_gs    = sd(gini_simpson, na.rm = TRUE),
    .groups  = "drop"
  ) %>%
  arrange(desc(range_gs))
# head(gs_spread_dom_year, 20)

# Plot this:
ggplot(gs_spread_dom_year,
       aes(x = reorder(region, range_gs),
           y = range_gs)) +
  geom_col() +
  coord_flip() +
  labs(
    title = paste("Scenario spread in domestic Gini–Simpson by state, year", year_sel_dom),
    x = "State (region)",
    y = "Range of GS across scenarios"
  ) +
  theme_minimal()

# 3.2.5.2. Dom - Heat Maps of Gini-Simpson Index 2020 to 2100 -------

## Standard G.S.I. value heatmap for Domestic
ggplot(gini_simpson_dom_water,
       aes(x = year,
           y = region,
           fill = gini_simpson)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_viridis_c(
    option   = "C",
    na.value = "grey90",
    name     = "Gini–Simpson"
  ) +
  labs(
    title = "Domestic water use-source diversity (Gini–Simpson)\nby state, year, and scenario",
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    strip.text  = element_text(size = 9),
    plot.title  = element_text(hjust = 0.5)
  )

## Delta G.S.I (change in gs relative to first year) for Domestic
ggplot(gs_delta_dom,
       aes(x = year,
           y = region,
           fill = gs_delta)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_gradient2(
    low      = "#b2182b",  # negative (less diverse)
    mid      = "white",
    high     = "#2166ac",  # positive (more diverse)
    midpoint = 0,
    na.value = "grey90",
    name     = paste0("Δ Gini–Simpson\nvs ", baseline_year_dom)
  ) +
  labs(
    title = paste("Change in domestic water use-source diversity (Δ Gini–Simpson)\n",
                  "relative to", baseline_year_dom),
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    strip.text  = element_text(size = 9),
    plot.title  = element_text(hjust = 0.5)
  )

## Non-zero Delta G.S.I for Domestic

# Find the regions that actually have a non-zero delta
regions_varying_gs_dom <- gs_delta_dom %>%
  summarize(
    any_change = any(!is.na(gs_delta) & gs_delta != 0),
    .by = region
  ) %>%
  filter(any_change) %>%
  pull(region)

# filter heat maps to those non-zero regions
gs_delta_dom_heat_varying <- gs_delta_dom %>%
  filter(region %in% regions_varying_gs_dom)

# plot
ggplot(gs_delta_dom_heat_varying,
       aes(x = year,
           y = region,
           fill = gs_delta)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_gradient2(
    low      = "#b2182b",
    mid      = "white",
    high     = "#2166ac",
    midpoint = 0,
    na.value = "grey90",
    name     = paste0("Δ Gini–Simpson\nvs ", baseline_year_dom)
  ) +
  labs(
    title = paste("Change in domestic water use-source diversity (Δ Gini–Simpson)\n",
                  "relative to", baseline_year_dom,
                  "(only states with non-zero change)"),
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    strip.text  = element_text(size = 9),
    plot.title  = element_text(hjust = 0.5)
  )

# 3.2.6. Plots for Mining Water use ----

# 3.2.6.1. Mining - State Maps of Gini-Simpson Index for 2020 ----

# Filter to 2020 Gini-Simpson(GS) for Mining
gs_2020_mining <- gini_simpson_mining_water %>%
  filter(year == 2020)

state_lookup <- data.frame(
  region     = state.abb,
  state_name = tolower(state.name),
  stringsAsFactors = FALSE
)

# add state names for mapping
gs_2020_mining_named <- gs_2020_mining %>%
  left_join(state_lookup, by = "region")

# Base US Map
# TODO: Consider improving map from "maps" to "sf" lib and use better projections
us_map <- map_data("state") %>%
  rename(state_name = region)

# Join gs data with map data
map_df_2020_mining <- us_map %>%
  left_join(gs_2020_mining_named,
            by = "state_name",
            relationship = "many-to-many") %>%
  filter(!is.na(scenario))

# Plot with 2x2 facets:
ggplot(map_df_2020_mining,
       aes(x = long, y = lat, group = group)) +
  geom_polygon(aes(fill = gini_simpson),
               color = "white", size = 0.2) +
  coord_fixed(1.3) +
  scale_fill_viridis_c(
    option   = "C",
    na.value = "grey90",
    name     = "Gini–Simpson"
  ) +
  facet_wrap(~ scenario, ncol = 2) +
  labs(
    title = "Diversity of mining water use sources (Gini–Simpson), 2020",
    x = NULL,
    y = NULL
  ) +
  theme_void() +
  theme(
    legend.position = "right",
    strip.text      = element_text(size = 9),
    plot.title      = element_text(hjust = 0.5)
  )

# All the scenarios look VERY similar with their Gini-Values, we should check if they differ
gs_spread_mining <- gini_simpson_mining_water %>%
  group_by(region, year) %>%
  summarize(
    min_gs   = min(gini_simpson, na.rm = TRUE),
    max_gs   = max(gini_simpson, na.rm = TRUE),
    range_gs = max_gs - min_gs,
    sd_gs    = sd(gini_simpson, na.rm = TRUE),
    .groups  = "drop"
  )

# Overall summary of how big the differences are
summary(gs_spread_mining$range_gs)
summary(gs_spread_mining$sd_gs)

# MAX variance across scenarios AND years
gs_spread_mining_sum <- gini_simpson_mining_water %>%
  group_by(region) %>%
  summarize(
    min_gs   = min(gini_simpson, na.rm = TRUE),
    max_gs   = max(gini_simpson, na.rm = TRUE),
    range_gs = max_gs - min_gs,
    sd_gs    = sd(gini_simpson, na.rm = TRUE),
    .groups  = "drop"
  )

# Scenario differences at a snapshot year
year_sel_mining <- 2020
gs_spread_mining_year <- gini_simpson_mining_water %>%
  filter(year == year_sel_mining) %>%
  group_by(region) %>%
  summarize(
    min_gs   = min(gini_simpson, na.rm = TRUE),
    max_gs   = max(gini_simpson, na.rm = TRUE),
    range_gs = max_gs - min_gs,
    sd_gs    = sd(gini_simpson, na.rm = TRUE),
    .groups  = "drop"
  ) %>%
  arrange(desc(range_gs))
# head(gs_spread_mining_year, 20)

# Plot this:
ggplot(gs_spread_mining_year,
       aes(x = reorder(region, range_gs),
           y = range_gs)) +
  geom_col() +
  coord_flip() +
  labs(
    title = paste("Scenario spread in mining Gini–Simpson by state, year", year_sel_mining),
    x = "State (region)",
    y = "Range of GS across scenarios"
  ) +
  theme_minimal()

# 3.2.6.2. Mining - Heat Maps of Gini-Simpson Index 2020 to 2100 ----

## Standard G.S.I. value heatmap for Mining
ggplot(gini_simpson_mining_water,
       aes(x = year,
           y = region,
           fill = gini_simpson)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_viridis_c(
    option   = "C",
    na.value = "grey90",
    name     = "Gini–Simpson"
  ) +
  labs(
    title = "Mining water use-source diversity (Gini–Simpson)\nby state, year, and scenario",
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    strip.text  = element_text(size = 9),
    plot.title  = element_text(hjust = 0.5)
  )

## Delta G.S.I (change in gs relative to first year) for Mining
ggplot(gs_delta_mining,
       aes(x = year,
           y = region,
           fill = gs_delta)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_gradient2(
    low      = "#b2182b",  # negative (less diverse)
    mid      = "white",
    high     = "#2166ac",  # positive (more diverse)
    midpoint = 0,
    na.value = "grey90",
    name     = paste0("Δ Gini–Simpson\nvs ", baseline_year_mining)
  ) +
  labs(
    title = paste("Change in mining water use-source diversity (Δ Gini–Simpson)\n",
                  "relative to", baseline_year_mining),
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    strip.text  = element_text(size = 9),
    plot.title  = element_text(hjust = 0.5)
  )

## Non-zero Delta G.S.I for Mining

# Find the regions that actually have a non-zero delta
regions_varying_gs_mining <- gs_delta_mining %>%
  summarize(
    any_change = any(!is.na(gs_delta) & gs_delta != 0),
    .by = region
  ) %>%
  filter(any_change) %>%
  pull(region)

# filter heat maps to those non-zero regions
gs_delta_mining_heat_varying <- gs_delta_mining %>%
  filter(region %in% regions_varying_gs_mining)

# plot
ggplot(gs_delta_mining_heat_varying,
       aes(x = year,
           y = region,
           fill = gs_delta)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_gradient2(
    low      = "#b2182b",
    mid      = "white",
    high     = "#2166ac",
    midpoint = 0,
    na.value = "grey90",
    name     = paste0("Δ Gini–Simpson\nvs ", baseline_year_mining)
  ) +
  labs(
    title = paste("Change in mining water use-source diversity (Δ Gini–Simpson)\n",
                  "relative to", baseline_year_mining,
                  "(only states with non-zero change)"),
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    strip.text  = element_text(size = 9),
    plot.title  = element_text(hjust = 0.5)
  )


# 3.2.x. Plots for Sector Comparison ----

# Snapshot plot -> (useful to change scenario and year)
scenario_sel <- "rcp85hotter_ssp5"
year_sel     <- 2050
gs_snap <- gs_compare %>%
  filter(scenario == scenario_sel,
         year     == year_sel)
ggplot(gs_snap,
       aes(x = gs_elec,
           y = gs_ind,
           label = region)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey60") +
  geom_point() +
  geom_text(size = 3, vjust = -0.5) +
  coord_equal() +
  labs(
    title = paste("Industrial vs Electricity water-source diversity\n",
                  scenario_sel, "–", year_sel),
    x = "GS (Electricity Water Use)",
    y = "GS (Industrial Water Use)"
  ) +
  theme_minimal()

# Plot for Relative Water Source Diversity (facetwrap heatmaps)
years_sel <- sort(unique(gs_compare$year))

gs_diff_heat <- gs_compare %>%
  mutate(gs_diff = gs_ind - gs_elec) %>%
  filter(year %in% years_sel)

ggplot(gs_compare,
       aes(x = year,
           y = region,
           fill = gs_diff)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_gradient2(
    low      = "#b2182b",  # industry less diverse than elec
    mid      = "white",
    high     = "#2166ac",  # industry more diverse than elec
    midpoint = 0,
    na.value = "grey90",
    name     = "GS_ind - GS_elec"
  ) +
  labs(
    title = "Relative water-source diversity (Industry - Electricity)\nby state, year, and scenario",
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    strip.text  = element_text(size = 9),
    plot.title  = element_text(hjust = 0.5)
  )


# Data Processing/Visualization for the CHANGE in relative water-source diversity

baseline_year <- 2020
gs_diff_delta <- gs_compare %>%
  group_by(scenario, region) %>%
  mutate(
    diff_base  = gs_diff[year == baseline_year][1],   # baseline GS_ind - GS_elec
    diff_delta = gs_diff - diff_base                  # change vs 2020
  ) %>%
  ungroup()

years_sel <- sort(unique(gs_diff_delta$year))
# e.g.: years_sel <- seq(2020, 2100, by = 5)

gs_diff_delta_heat <- gs_diff_delta %>%
  filter(year %in% years_sel)

ggplot(gs_diff_delta_heat,
       aes(x = year,
           y = region,
           fill = diff_delta)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_gradient2(
    low      = "#b2182b",  # industry becomes less diverse vs elec than in 2020
    mid      = "white",
    high     = "#2166ac",  # industry becomes more diverse vs elec than in 2020
    midpoint = 0,
    na.value = "grey90",
    name     = paste0("Δ(GS_ind - GS_elec)\nvs ", baseline_year)
  ) +
  labs(
    title = paste(
      "Change in relative water-source diversity (Industry - Electricity)\n",
      "relative to", baseline_year
    ),
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    strip.text  = element_text(size = 9),
    plot.title  = element_text(hjust = 0.5)
  )

#Keep only those states that ever have a meaningful difference in GS_ind − GS_elec
threshold <- 0.025

gs_compare_sig <- gs_compare %>%
  mutate(gs_diff = gs_ind - gs_elec)

regions_significant <- gs_compare_sig %>%
  group_by(region) %>%
  summarize(
    any_large = any(abs(gs_diff) > threshold, na.rm = TRUE),
    .groups   = "drop"
  ) %>%
  filter(any_large) %>%
  pull(region)

years_sel <- sort(unique(gs_compare_sig$year))  # or seq(2020, 2100, by = 5)

gs_diff_heat_sig <- gs_compare_sig %>%
  filter(
    year   %in% years_sel,
    region %in% regions_significant
  )

ggplot(gs_diff_heat_sig,
       aes(x = year,
           y = region,
           fill = gs_diff)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_gradient2(
    low      = "#b2182b",  # industry less diverse than elec
    mid      = "white",
    high     = "#2166ac",  # industry more diverse than elec
    midpoint = 0,
    na.value = "grey90",
    name     = "GS_ind - GS_elec"
  ) +
  labs(
    title = "Relative water-source diversity (Industry - Electricity)\nby state, year, and scenario\n(only states with |diff| > 0.025 at least once)",
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    strip.text  = element_text(size = 9),
    plot.title  = element_text(hjust = 0.5)
  )

# 4. Energy-water analysis ----------------------------------------------------

# 4.1. Process energy-water data ----

# 4.1.1. Aggregate Energy for Water ----

# 4.1.2. Aggregate Water for Energy ----

# Clean up initial df
water_4_energy <- energy_water_L1 %>%
  filter(level == 1) %>%
  select(-c("ssp", "rcp","source_key", "source_position","target_position", "level","color","units","diagram"))
# columns now: scenario, region, year, source, target, value

# Define sector groups for "water for energy" (W4E)
water_sector_map <- tribble(
  ~target,                ~sector_group,
  "Irrigation Water Use", "Agriculture",
  "Livestock Water Use",  "Agriculture",
  "Domestic Water Use",   "PublicWaterSupply",
  "Industrial Water Use", "Industry",
  "Mining Water Use",     "Mining",
  "Electricity Water Use","Electricity"
  # add more rows here later if you decide to treat municipal water, wastewater separately
)

# We want to avoid double counting so we'll use:
# source = "Pacific and Arctic Coast" → target = "Electricity Water Use" #Structure, instead of
# source = "Electricity Water Use" → target = "Gen III"
water_4e_tagged <- water_4_energy %>%
  inner_join(water_sector_map, by = "target")

# State-level W4E by sector
water_sector_state <- water_4e_tagged %>%
  group_by(scenario, region, year, sector_group) %>%
  summarize(
    water_km3 = sum(value, na.rm = TRUE),
    .groups   = "drop"
  )

# National-level W4E by sector
water_sector_national <- water_sector_state %>%
  group_by(scenario, year, sector_group) %>%
  summarize(
    water_km3 = sum(water_km3, na.rm = TRUE),
    .groups   = "drop"
  )


# 4.1.3. Average Water Intensity of Electricity Generation ----
# Water intensity = electricity water use (km^3) / electricity (EJ), by
# state, year, and scenario.

# Water: level 1, target == Electricity Water Use, one value per state/year/scenario
elec_water_state <- water_df %>%
  filter(level == 1, target == "Electricity Water Use") %>%
  group_by(scenario, region, year) %>%
  summarize(
    elec_water_km3 = sum(value, na.rm = TRUE),
    .groups = "drop"
  )

# Energy: level 1, source == Electricity, one value per state/year/scenario
elec_energy_state <- energy_df_L1 %>%
  filter(level == 1, target == "Electricity") %>%   # <- key change (I'm curious about this vs source = Electricity)
  group_by(scenario, region, year) %>%
  summarize(
    elec_energy_EJ = sum(value, na.rm = TRUE),
    .groups = "drop"
  )

# Combine and calculate intensity (km^3 / EJ); NA where there is no electricity
elec_water_intensity <- elec_water_state %>%
  inner_join(elec_energy_state, by = c("scenario", "region", "year")) %>%
  mutate(
    water_intensity = if_else(elec_energy_EJ > 0,
                              elec_water_km3 / elec_energy_EJ,
                              NA_real_)
  )

# Change in intensity relative to the baseline year
baseline_year_wi <- 2020

wi_delta <- elec_water_intensity %>%
  group_by(scenario, region) %>%
  mutate(
    wi_base  = water_intensity[year == baseline_year_wi][1],
    wi_delta = water_intensity - wi_base
  ) %>%
  ungroup()

## Non-zero Delta water intensity (only states that actually change)
# Find regions that have at least one non-zero delta across scenarios/years
regions_varying_wi <- wi_delta %>%
  summarize(
    any_change = any(!is.na(wi_delta) & wi_delta != 0),
    .by = region
  ) %>%
  filter(any_change) %>%
  pull(region)

# Filter heatmap data to those regions
wi_delta_heat_varying <- wi_delta %>%
  filter(region %in% regions_varying_wi)

# Spread of intensity across scenarios, by state and year
wi_spread <- elec_water_intensity %>%
  group_by(region, year) %>%
  summarize(
    min_wi   = min(water_intensity, na.rm = TRUE),
    max_wi   = max(water_intensity, na.rm = TRUE),
    range_wi = max_wi - min_wi,
    sd_wi    = sd(water_intensity, na.rm = TRUE),
    var_wi   = var(water_intensity, na.rm = TRUE),
    .groups  = "drop"
  )

# Spread across scenarios AND years, by state
wi_spread_state <- elec_water_intensity %>%
  group_by(region) %>%
  summarize(
    min_wi   = min(water_intensity, na.rm = TRUE),
    max_wi   = max(water_intensity, na.rm = TRUE),
    range_wi = max_wi - min_wi,
    sd_wi    = sd(water_intensity, na.rm = TRUE),
    var_wi   = var(water_intensity, na.rm = TRUE),
    .groups  = "drop"
  )

# 4.2 Visualize energy-water data ----

# 4.1.1. Plots for Aggregate Energy for Water ----

# 4.2.2. Plots for Aggregate Water for Energy ----

# National W4E by sector over time, faceted by scenario
ggplot(water_sector_national,
       aes(x = year,
           y = water_km3,
           color = sector_group)) +
  geom_line() +
  facet_wrap(~ scenario) +
  labs(
    title = "National water demand by sector (W4E) by scenario",
    x = "Year",
    y = "Water demand (km³)",
    color = "Sector"
  ) +
  theme_minimal()

# State‑level W4E for selected year, faceted by sector
year_sel <- 2050

ggplot(water_sector_state %>%
         filter(year == year_sel),
       aes(x = region,
           y = water_km3,
           fill = sector_group)) +
  geom_col(position = "dodge") +
  coord_flip() +
  facet_wrap(~ scenario) +
  labs(
    title = paste("State-level water demand by sector (W4E), year", year_sel),
    x = "State (region)",
    y = "Water demand (km³)",
    fill = "Sector"
  ) +
  theme_minimal() +
  theme(axis.text.y = element_text(size = 6))
# State‑level W4E for selected year, faceted by sector, WITHOUT AG
ggplot(water_sector_state %>%
         filter(year == year_sel) %>% filter(sector_group != "Agriculture"),
       aes(x = region,
           y = water_km3,
           fill = sector_group)) +
  geom_col(position = "dodge") +
  coord_flip() +
  facet_wrap(~ scenario) +
  labs(
    title = paste("State-level water demand by sector (W4E), year", year_sel),
    x = "State (region)",
    y = "Water demand (km³)",
    fill = "Sector"
  ) +
  theme_minimal() +
  theme(axis.text.y = element_text(size = 6))

## Sample Centroid Plot

# Base US map
us_map <- map_data("state") %>%
  rename(state_name = region)

# Approximate centroids: mean lon/lat per state polygon
us_centroids <- us_map %>%
  group_by(state_name) %>%
  summarize(
    lon = mean(long),
    lat = mean(lat),
    .groups = "drop"
  )

# Abbrev -> state_name lookup (same as before)
state_lookup <- data.frame(
  region     = state.abb,
  state_name = tolower(state.name),
  stringsAsFactors = FALSE
)

# water_sector_state: scenario, region (state abbr), year, sector_group, water_km3

scenario_sel <- "rcp45hotter_ssp3"
year_sel     <- 2050

# Optionally focus on a subset of sectors to reduce clutter
sectors_focus <- c("Agriculture", "PublicWaterSupply", "Electricity")  # adjust as needed

water_state_plot <- water_sector_state %>%
  filter(
    scenario == scenario_sel,
    year     == year_sel,
    sector_group %in% sectors_focus
  ) %>%
  left_join(state_lookup, by = "region") %>%
  left_join(us_centroids,   by = "state_name")

water_state_plot <- water_state_plot %>%
  arrange(desc(water_km3))  # largest circles drawn first

#Plot
ggplot() +
  # Base map
  geom_polygon(
    data = us_map,
    aes(x = long, y = lat, group = group),
    fill = "grey95", color = "white", size = 0.2
  ) +
  coord_fixed(1.3) +

  # Circles at state centroids
  geom_point(
    data = water_state_plot,
    aes(x = lon, y = lat, size = water_km3, fill = sector_group),
    shape = 21, alpha = 0.6, color = "black"
  ) +

  scale_size_continuous(
    range = c(2, 15),  # adjust min/max circle sizes
    name  = "Water use (km³)"
  ) +
  scale_fill_brewer(
    palette = "Set2",
    name    = "Sector"
  ) +
  labs(
    title = paste(
      "State-level water demand by sector (W4E):",
      scenario_sel, "–", year_sel
    ),
    x = NULL,
    y = NULL
  ) +
  theme_void() +
  theme(
    legend.position = "right",
    plot.title      = element_text(hjust = 0.5)
  )

# 4.2.3. Plots for Average Water Intensity of Electricity Generation ----

## Heatmap of water intensity across scenarios and modeled time periods
ggplot(elec_water_intensity,
       aes(x = year,
           y = region,
           fill = water_intensity)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_viridis_c(
    option   = "C",
    na.value = "grey90",
    name     = "Water intensity\n(km³/EJ)"
  ) +
  labs(
    title = "Average water intensity of electricity generation\nby state, year, and scenario",
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    strip.text  = element_text(size = 9),
    plot.title  = element_text(hjust = 0.5)
  )

## Heatmap of delta water intensity (relative to baseline year)
ggplot(wi_delta,
       aes(x = year,
           y = region,
           fill = wi_delta)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_gradient2(
    low      = "#2166ac",  # negative (less water per EJ)
    mid      = "white",
    high     = "#b2182b",  # positive (more water per EJ)
    midpoint = 0,
    na.value = "grey90",
    name     = paste0("Δ Water intensity\n(km³/EJ) vs ", baseline_year_wi)
  ) +
  labs(
    title = paste("Change in average water intensity of electricity generation\n",
                  "relative to", baseline_year_wi),
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    strip.text  = element_text(size = 9),
    plot.title  = element_text(hjust = 0.5)
  )

# Plot: only states with non-zero change in water intensity
ggplot(wi_delta_heat_varying,
       aes(x = year,
           y = region,
           fill = wi_delta)) +
  geom_tile(color = "grey80") +
  facet_wrap(~ scenario) +
  scale_fill_gradient2(
    low      = "#2166ac",  # negative (less water per EJ)
    mid      = "white",
    high     = "#b2182b",  # positive (more water per EJ)
    midpoint = 0,
    na.value = "grey90",
    name     = paste0("Δ Water intensity\n(km³/EJ) vs ", baseline_year_wi)
  ) +
  labs(
    title = paste(
      "Change in average water intensity of electricity generation\n",
      "relative to", baseline_year_wi,
      "(only states with non-zero change)"
    ),
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    strip.text  = element_text(size = 9),
    plot.title  = element_text(hjust = 0.5)
  )

## US state map for a given scenario and year
scenario_sel_wi <- "rcp45hotter_ssp3"
year_sel_wi     <- 2020

state_lookup <- data.frame(
  region     = state.abb,
  state_name = tolower(state.name),
  stringsAsFactors = FALSE
)
us_map <- map_data("state") %>%
  rename(state_name = region)

wi_map_df <- elec_water_intensity %>%
  filter(scenario == scenario_sel_wi, year == year_sel_wi) %>%
  left_join(state_lookup, by = "region")

map_df_wi <- us_map %>%
  left_join(wi_map_df, by = "state_name", relationship = "many-to-many")

ggplot(map_df_wi,
       aes(x = long, y = lat, group = group)) +
  geom_polygon(aes(fill = water_intensity),
               color = "white", linewidth = 0.2) +
  coord_fixed(1.3) +
  scale_fill_viridis_c(
    option   = "C",
    na.value = "grey90",
    name     = "Water intensity\n(km³/EJ)"
  ) +
  labs(
    title = paste("Average water intensity of electricity generation:",
                  scenario_sel_wi, "–", year_sel_wi),
    x = NULL,
    y = NULL
  ) +
  theme_void() +
  theme(
    legend.position = "right",
    plot.title      = element_text(hjust = 0.5)
  )

## US state maps for all scenarios at a given year (facet by scenario)
# Reuse year_sel_wi; ignore scenario_sel_wi here
wi_map_df_all <- elec_water_intensity %>%
  filter(year == year_sel_wi) %>%                   # only fix the year
  left_join(state_lookup, by = "region")

map_df_wi_all <- us_map %>%
  left_join(wi_map_df_all,
            by = "state_name",
            relationship = "many-to-many") %>%
  filter(!is.na(scenario))  # drop polygons with no data, avoid NA facet

ggplot(map_df_wi_all,
       aes(x = long, y = lat, group = group)) +
  geom_polygon(aes(fill = water_intensity),
               color = "white", linewidth = 0.2) +
  coord_fixed(1.3) +
  scale_fill_viridis_c(
    option   = "C",
    na.value = "grey90",
    name     = "Water intensity\n(km³/EJ)"
  ) +
  facet_wrap(~ scenario, ncol = 2) +
  labs(
    title = paste("Average water intensity of electricity generation by state\n",
                  "All scenarios – year", year_sel_wi),
    x = NULL,
    y = NULL
  ) +
  theme_void() +
  theme(
    legend.position = "right",
    strip.text      = element_text(size = 9),
    plot.title      = element_text(hjust = 0.5)
  )

## Variance in water intensity across scenarios and years
# (a) Scenario spread (SD across scenarios) by state and year
ggplot(wi_spread,
       aes(x = year,
           y = region,
           fill = sd_wi)) +
  geom_tile(color = "grey80") +
  scale_fill_viridis_c(
    option   = "C",
    trans    = "sqrt",       # <-- square-root scale OR "log10"
    na.value = "grey90",
    name     = "SD across\nscenarios\n(km³/EJ)"
  ) +
  labs(
    title = "Scenario spread in water intensity of electricity generation\nby state and year",
    x = "Year",
    y = "State (region)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    plot.title  = element_text(hjust = 0.5)
  )

# (b) Variance across all scenarios AND years, by state
ggplot(wi_spread_state,
       aes(x = reorder(region, var_wi),
           y = var_wi)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Variance in water intensity of electricity generation\nacross scenarios and years",
    x = "State (region)",
    y = "Variance ((km³/EJ)²)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 6),
    plot.title  = element_text(hjust = 0.5)
  )

# 5. Previous analysis / reference code ---------------------------------------

# Figures and exploratory code from the earlier analysis.




# 2. Data Exploration  ---------------------------------------------------------

###EVERYTHING BELOW THIS LINE USED TO PREPARE FIGURES IN 11.9.26 UPDATE PPTX###
#_____________________________________________________________________________#
#energy_df_raw <- arrow::read_parquet("output/gcam_usa_energy.parquet")

# # 2.1 - gcam_usa_energy.parquet prep ----
#
# #cat("Rows:", nrow(energy_df_raw), "  Columns:", ncol(energy_df_raw), "\n")
# #(^) Can run the code to see # of rows and cols (also just check the df in
# # the environment tab on the right if using RStudio)
#
# colnames(energy_df_raw)
# # 11 Columns: scenario(IM3 Scenarios - 8 total), region (US-states),
# # year(2020-2100), source
#
# # Create a new data frame with valuable information about the original
# energy_data_summary <- energy_df_raw %>%
#   #Aggregates the raw df into single row of values
#   summarize(
#     #Specifies all columns, and lists the functions to be applied to each one)
#     across(everything(), list(
#       n_missing = function(x) sum(is.na(x)),
#       n_unique  = function(x) dplyr::n_distinct(x)
#       #Because 2 functions were specified, 2 summary values are created per col
#       #which actually results in doubling the amount of cols from the raw df
#     ),
#     .names = "{.col}X.X{.fn}"   # use "X.X" as separator
#     )
#   ) %>%
#   # Makes the data more readable
#   pivot_longer(
#     cols = everything(),
#     names_to  = c("column", ".value"),
#     names_sep = "X.X"          # split cols using "X.X" separator from earlier
#   )
#
# #Creates df for paper scenarios:
# energy_df_core <- energy_df_raw #%>%
#   #only interested in cooler scenarios, actually commented this out
#   #filter(scenario %in% c("rcp45cooler_ssp3","rcp45cooler_ssp5","rcp85cooler_ssp3","rcp85cooler_ssp5"))
#
# # Deduplicate edges across levels
# # Levels are useful for Sankey visualization, but pretty useless when working
# # with data directly, so i'm dropping the duplicated values.
#
# energy_edges <- energy_df_core %>%
#   distinct(scenario, region, year, source, target, units, diagram, value)
# # Note: X EJ of [source] flows to [target] in [scenario, region, year]
# # TODO: Why are some "losses"(target) negative and some positive?
#
# cat("Rows in core:", nrow(energy_df_core), "\n")
# cat("Rows in deduplicated edges:", nrow(energy_edges), "\n")
#
# # Trying to figure out what these negative edges are?
# neg_edges <- energy_edges %>%
#   filter(value < 0)
# # They are ALL hydrogen to losses
#
# # Exemption for negative values
# energy_edges_no_neg <- energy_edges %>%
#   filter(source != "Hydrogen" | target != "Losses")
#
# # 2.2.1 - energy data processing ----
#
# # Inspect unique targets
# targets <- sort(unique(energy_edges_no_neg$target))
# targets
#
# # What are the different targets at different levels:
#
# #Level 1 -
# energy_df_L1 <- energy_df_core %>%
#   filter(level == 1)
#
# targets_L1 <- sort(unique(energy_df_L1$target))
#
# #Level 2 -
# energy_df_L2 <- energy_df_core %>%
#   filter(level == 2)
#
# targets_L2 <- sort(unique(energy_df_L2$target))
#
# #Level 3 -
# energy_df_L3 <- energy_df_core %>%
#   filter(level == 3)
#
# targets_L3 <- sort(unique(energy_df_L3$target))
#
#
# # 2.2.1.1 - Electricity Generation ----
#
# #TODO: this actually isn't elec gen at all (it's energy inputs for elec gen)
#
# # Let's start with the most aggregate sankey data (i.e. Level 1)
# elec_gen_df_L1 <- energy_df_L1 %>%
#   filter(source == "Electricity") %>%
#   select(-c("source_color","target_color","level","diagram")) %>%
#   group_by(scenario,region,year) %>%
#   mutate(value = sum(value)) %>%
#   select(-target) %>%
#   distinct() %>%
#   ungroup()
#
# #Select Scenario for single-scenario visualizations
# scen_select_elec <- "rcp45cooler_ssp5"
# #Select year for single year visualizations:
# year_select_elec <- 2025
#
# # Plot a Single Scenario Heat Map
# ggplot(elec_gen_df_L1 %>% filter(scenario == scen_select_elec),
#        aes(x = year,
#            y = region,
#            fill = value)) +
#   geom_tile(color = "grey80") +
#   scale_fill_viridis_c(option = "C",
#                        #Use a nonlinear transformation (sqrt or log)
#                        #to spread the lower values
#                        trans = "sqrt"   # or "log10"
#   ) +
#   labs(
#     title = paste("Electricity gen by state and year -", scen_select_elec),
#     x = "Year",
#     y = "State (region)",
#     fill = "Value (EJ)"
#   ) +
#   theme_minimal() +
#   theme(
#     axis.text.y = element_text(size = 6)
#   )
#
# # Plot a multi-scenario heat map
# ggplot(elec_gen_df_L1,
#        aes(x = year,
#            y = region,
#            fill = value)) +
#   geom_tile(color = "grey80") +
#   scale_fill_viridis_c(
#     option = "C",
#     trans = "sqrt"   # or "log10"
#   ) +
#   facet_wrap(~ scenario) +     #toggle this line to facet by scenario
#   labs(
#     title = "Electricity gen by state, year, and scenario (sqrt scale)",
#     x = "Year",
#     y = "State (region)",
#     fill = "Value (EJ)"
#   ) +
#   theme_minimal() +
#   theme(axis.text.y = element_text(size = 6))
#
# # Plotting USA Heatmap for scenario and year
# # prep df with earlier inputs
# elec_sel <- elec_gen_df_L1 %>%
#   filter(scenario == scen_select_elec,
#          year     == year_select_elec)
# # Map region abbreviations -> state names
# state_lookup <- data.frame(
#   region     = state.abb,
#   state_name = tolower(state.name),
#   stringsAsFactors = FALSE
# )
# state_vals_named_elec <- elec_sel %>%
#   left_join(state_lookup, by = "region")
#
# # Check any regions that didn't match (e.g., DC, PR)
# missing <- state_vals_named_elec %>%
#   filter(is.na(state_name))
# if (nrow(missing) > 0) {
#   print(missing)
# }
# # Get US map data and join
# us_map <- map_data("state") %>%
#   rename(state_name = region)
# map_df_elec <- us_map %>%
#   left_join(state_vals_named_elec, by = "state_name")
# # 5. Plot the map
# ggplot(map_df_elec, aes(x = long, y = lat, group = group)) +
#   geom_polygon(aes(fill = value), color = "white", linewidth = 0.2) +
#   coord_fixed(1.3) +
#   scale_fill_viridis_c(option = "C",
#                        trans = "sqrt"   # or "log10"
#   ) +
#   labs(
#     title = paste("Electricity gen by state -", scen_select_elec, "year", year_select_elec),
#     fill  = "Value (EJ)"
#   ) +
#   theme_void() +
#   theme(
#     legend.position = "right",
#     plot.title = element_text(hjust = 0.5)
#   )
#
# # From looking at the results, I want to see how each state has changed
# # across scenarios and time in a more quantitative way
# # to do this, let's start off by creating a data set for just 2 years for all
# # states and all scenarios, then let's calculate a start year ranking and end
# # end year ranking, then let's diff them to see the change in national relevance
# # I guess I could also do this by just calculating each states share of total elec gen
# # Why not both? Rankings are good for finding interesting states, and total
# # share of elec gen is actually interesting info
#
#
# ## Data frame Comparing National Rankings
#
# # Start by selecting the years to compare
# start_year <- 2020
# end_year   <- 2050
#
# # filter L1 elec gen datafram for the 2 comparison years, and calculate ranks
# elec_rank_two_years <- elec_gen_df_L1 %>%
#   filter(year %in% c(start_year, end_year)) %>%
#   group_by(scenario, year) %>%
#   mutate(
#     rank = rank(-value, ties.method = "min")  # descending: largest value gets rank 1
#   ) %>%
#   ungroup()
#
# # calculate how the rank has changed from the start year to end year
# rank_change <- elec_rank_two_years %>%
#   group_by(scenario, region) %>%
#   summarize(
#     rank_start = rank[year == start_year],
#     rank_end   = rank[year == end_year],
#     .groups    = "drop"
#   ) %>%
#   mutate(rank_diff = rank_start - rank_end)
#
# # visualization for the change "rank" for 1 scenario
# scenario_sel <- "rcp45cooler_ssp3"
# rank_change %>%
#   filter(scenario == scenario_sel) %>%
#   ggplot(aes(x = reorder(region, rank_diff),
#              y = rank_diff)) +
#   geom_col() +
#   coord_flip() +
#   labs(
#     title = paste("Change in state electricity rank,", scenario_sel,
#                   "from", start_year, "to", end_year),
#     x = "State (region)",
#     y = "Rank change (start - end)"
#   ) +
#   theme_minimal()
#
# # Looking across scenarios at average and variability of rank diff per region:
# rank_change_summary <- rank_change %>%
#   group_by(region) %>%
#   summarize(
#     mean_rank_diff = mean(rank_diff, na.rm = TRUE),
#     sd_rank_diff   = sd(rank_diff, na.rm = TRUE),
#     min_rank_diff  = min(rank_diff, na.rm = TRUE),
#     max_rank_diff  = max(rank_diff, na.rm = TRUE),
#     n_scenarios    = n(),
#     .groups        = "drop"
#   )
#
#
# # consistency of direction (gainers vs losers)
# rank_change_direction <- rank_change %>%
#   group_by(region) %>%
#   summarize(
#     n_up   = sum(rank_diff > 0, na.rm = TRUE),  # # scenarios where rank improved (moved up)
#     n_down = sum(rank_diff < 0, na.rm = TRUE),  # # where rank worsened
#     n_zero = sum(rank_diff == 0, na.rm = TRUE),
#     .groups = "drop"
#   )
#
# # Putting all the info into 1
# rank_change_all <- rank_change_summary %>%
#   left_join(rank_change_direction, by = "region")
#
# # Visualizing this info:
# ggplot(rank_change_all,
#        aes(x = mean_rank_diff,
#            y = sd_rank_diff,
#            label = region)) +
#   geom_point() +
#   geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
#   geom_vline(xintercept = 0, linetype = "dashed", color = "grey60") +
#   geom_text(size = 3, vjust = -0.5) +
#   labs(
#     title = paste("State rank change in electricity, across scenarios",
#                   "(from", start_year, "to", end_year, ")"),
#     x = "Mean rank change (start - end, negative = moves down)",
#     y = "SD of rank change across scenarios"
#   ) +
#   theme_minimal()
#
#
#
# # 2.2.1.2 - Industrial Energy Consumption ----
#
# # Let's start with the most aggregate sankey data (i.e. Level 1)
# industry_df_L1 <- energy_df_L1 %>%
#   filter(target == "Industry") %>%
#   select(-c("source_color","target_color","level","diagram")) %>%
#   group_by(scenario,region,year) %>%
#   mutate(value = sum(value)) %>%
#   select(-source) %>%
#   distinct() %>%
#   ungroup()
#
# #Select Scenario for single-scenario visualizations
# scen_select_ind <- "rcp45cooler_ssp3"
# #Select year for single year visualizations:
# year_select_ind <- 2050
#
# # Plot a Single Scenario Heat Map
# ggplot(industry_df_L1 %>% filter(scenario == scen_select_ind),
#        aes(x = year,
#            y = region,
#            fill = value)) +
#   geom_tile(color = "grey80") +
#   scale_fill_viridis_c(option = "C",
#                        #Use a nonlinear transformation (sqrt or log)
#                        #to spread the lower values
#                        trans = "sqrt"   # or "log10"
#   ) +
#   labs(
#     title = paste("Energy Inputs to Industry by state and year -", scen_select_ind),
#     x = "Year",
#     y = "State (region)",
#     fill = "Value (EJ)"
#   ) +
#   theme_minimal() +
#   theme(
#     axis.text.y = element_text(size = 6)
#   )
#
# # Plot a multi-scenario heat map
# ggplot(industry_df_L1 #%>% filter_out(region == "TX")
#        ,
#        aes(x = year,
#            y = region,
#            fill = value)) +
#   geom_tile(color = "grey80") +
#   scale_fill_viridis_c(
#     option = "C",
#     trans = "sqrt"   # or "log10"
#   ) +
#   facet_wrap(~ scenario) +     #toggle this line to facet by scenario
#   labs(
#     title = "Energy Inputs to Industry by state, year, and scenario (sqrt scale)",
#     x = "Year",
#     y = "State (region)",
#     fill = "Value (EJ)"
#   ) +
#   theme_minimal() +
#   theme(axis.text.y = element_text(size = 6))
#
# # Plotting USA Heatmap for scenario and year
# # prep df with earlier inputs
# ind_sel <- industry_df_L1 %>%
#   filter(scenario == scen_select_ind,
#          year     == year_select_ind)
# # Map region abbreviations -> state names
# state_lookup <- data.frame(
#   region     = state.abb,
#   state_name = tolower(state.name),
#   stringsAsFactors = FALSE
# )
# state_vals_named_ind <- ind_sel %>%
#   left_join(state_lookup, by = "region")
#
# # Check any regions that didn't match (e.g., DC, PR)
# missing <- state_vals_named_ind %>%
#   filter(is.na(state_name))
# if (nrow(missing) > 0) {
#   print(missing)
# }
# # Get US map data and join
# us_map <- map_data("state") %>%
#   rename(state_name = region)
# map_df_ind <- us_map %>%
#   left_join(state_vals_named_ind, by = "state_name")
# # 5. Plot the map
# ggplot(map_df_ind, aes(x = long, y = lat, group = group)) +
#   geom_polygon(aes(fill = value), color = "white", linewidth = 0.2) +
#   coord_fixed(1.3) +
#   scale_fill_viridis_c(option = "C",
#                        trans = "sqrt"   # or "log10"
#   ) +
#   labs(
#     title = paste("Energy Inputs to Industry by state -", scen_select_ind, "year", year_select_ind),
#     fill  = "Value (EJ)"
#   ) +
#   theme_void() +
#   theme(
#     legend.position = "right",
#     plot.title = element_text(hjust = 0.5)
#   )
#
# ## Data frame Comparing National Rankings
#
# # Start by selecting the years to compare
# start_year <- 2020
# end_year   <- 2050
#
# # filter L1 ind datafram for the 2 comparison years, and calculate ranks
# ind_rank_two_years <- industry_df_L1 %>%
#   filter(year %in% c(start_year, end_year)) %>%
#   group_by(scenario, year) %>%
#   mutate(
#     rank = rank(-value, ties.method = "min")  # descending: largest value gets rank 1
#   ) %>%
#   ungroup()
#
# # calculate how the rank has changed from the start year to end year
# rank_change_ind <- ind_rank_two_years %>%
#   group_by(scenario, region) %>%
#   summarize(
#     rank_start = rank[year == start_year],
#     rank_end   = rank[year == end_year],
#     .groups    = "drop"
#   ) %>%
#   mutate(rank_diff = rank_start - rank_end)
#
# # visualization for the change "rank" for 1 scenario
# scenario_sel <- "rcp45cooler_ssp3"
# rank_change_ind %>%
#   filter(scenario == scenario_sel) %>%
#   ggplot(aes(x = reorder(region, rank_diff),
#              y = rank_diff)) +
#   geom_col() +
#   coord_flip() +
#   labs(
#     title = paste("Change in state industrial energy use rank,", scenario_sel,
#                   "from", start_year, "to", end_year),
#     x = "State (region)",
#     y = "Rank change (start - end)"
#   ) +
#   theme_minimal()
#
# # Looking across scenarios at average and variability of rank diff per region:
# rank_change_ind_summary <- rank_change_ind %>%
#   group_by(region) %>%
#   summarize(
#     mean_rank_diff = mean(rank_diff, na.rm = TRUE),
#     sd_rank_diff   = sd(rank_diff, na.rm = TRUE),
#     min_rank_diff  = min(rank_diff, na.rm = TRUE),
#     max_rank_diff  = max(rank_diff, na.rm = TRUE),
#     n_scenarios    = n(),
#     .groups        = "drop"
#   )
#
#
# # consistency of direction (gainers vs losers)
# rank_change_ind_direction <- rank_change_ind %>%
#   group_by(region) %>%
#   summarize(
#     n_up   = sum(rank_diff > 0, na.rm = TRUE),  # # scenarios where rank improved (moved up)
#     n_down = sum(rank_diff < 0, na.rm = TRUE),  # # where rank worsened
#     n_zero = sum(rank_diff == 0, na.rm = TRUE),
#     .groups = "drop"
#   )
#
# # Putting all the info into 1
# rank_change_ind_all <- rank_change_ind_summary %>%
#   left_join(rank_change_ind_direction, by = "region")
#
# # Visualizing this info:
# ggplot(rank_change_ind_all,
#        aes(x = mean_rank_diff,
#            y = sd_rank_diff,
#            label = region)) +
#   geom_point() +
#   geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
#   geom_vline(xintercept = 0, linetype = "dashed", color = "grey60") +
#   geom_text(size = 3, vjust = -0.5) +
#   labs(
#     title = paste("State rank change in industrial energy use, across scenarios",
#                   "(from", start_year, "to", end_year, ")"),
#     x = "Mean rank change (start - end, negative = moves down)",
#     y = "SD of rank change across scenarios"
#   ) +
#   theme_minimal()
#
#
# # 2.2.1.2 - Electricity generation reliance on fossil fuel supplies ----
#
# #define fossil fuels
# # All inputs to electricity = "Gen III" "Hydropower" "Natural Gas CC" "Onshore"
# #"PV" "Offshore" "Biomass IGCC" "Biomass Conv" "Coal IGCC CCS" "Gas CT"
# #"Coal Conv Pul" "Gen II LWR" "Natural Gas  CC CCS" "Coal Conv Pul CCS" "CSP"
# # "Geothermal" "Coal IGCC" "Liquid Fuels CC" "Steam"
#
# FOSSIL_FUELS <- c("Natural Gas CC",
#                   "Natural Gas CC CCS",
#                   "Gas CT",
#                   "Coal Conv Pul",
#                   "Coal Conv Pul CCS",
#                   "Coal IGCC",
#                   "Coal IGCC CCS",
#                   "Liquid Fuels CC")
#
# # Let's make a fossil fuel elec gen df(i.e. Level 1)
# FF4_elec_df_L1 <- energy_df_L1 %>%
#   filter(source %in% FOSSIL_FUELS) %>%
#   filter(target == "Electricity") %>%
#   select(-c("source_color","target_color","level","diagram")) %>%
#   group_by(scenario,region,year) %>%
#   mutate(value = sum(value)) %>%
#   select(-c("source", "target")) %>%
#   distinct() %>%
#   ungroup() %>%
#   rename(FF4_elec_value = value)
# # Then make a total energy for elec gen df (i.e. Level 1)
# NRG4_elec_gen_df_L1 <- energy_df_L1 %>%
#   filter(target == "Electricity") %>%
#   select(-c("source_color","target_color","level","diagram")) %>%
#   group_by(scenario,region,year) %>%
#   mutate(value = sum(value)) %>%
#   select(-source) %>%
#   distinct() %>%
#   ungroup() %>%
#   rename(energy4_elec_total_value = value) %>%
#   select(-target)
# # Let's calculate Elec Gen reliance on FF now (combine the files)
# elec_ff_reliance_df <- FF4_elec_df_L1 %>%
#   left_join(NRG4_elec_gen_df_L1) %>%
#   mutate(elec_ff_reliance = FF4_elec_value / energy4_elec_total_value)
# #our FF representation wasn't right, we were getting values >1 for reliance
# #this is because we were using elec gen (which doesn't include losses)
# #since we are just looking at energy inputs for reliance, we made a new df
# #for energy inputs to elec (elec as target)
#
# #Some scenarios where 100% of elec gen in DC is fossil fuel, but no higher
# ##Plotting Heatmap:
# # Plotting USA Heatmap for scenario and year
# # Start by selecting the scenario and year
# scen_select_FF <- "rcp85cooler_ssp5"
# year_select_FF   <- 2050
# # prep df with earlier inputs
# FF_reliance_sel <- elec_ff_reliance_df %>%
#   filter(scenario == scen_select_FF,
#          year     == year_select_FF) %>%
#   select(-c("FF4_elec_value","energy4_elec_total_value")) %>%
#   rename(value = "elec_ff_reliance")
# # Map region abbreviations -> state names
# state_vals_named_FF_reliance <- FF_reliance_sel %>%
#   left_join(state_lookup, by = "region") #state look up defined up above
#
# # Check any regions that didn't match (e.g., DC, PR)
# missing <- state_vals_named_FF_reliance %>%
#   filter(is.na(state_name))
# if (nrow(missing) > 0) {
#   print(missing)
# }
# # Get US map data and join
# map_df_FF_reliance <- us_map %>% #us_map defined earlier (not specific)
#   left_join(state_vals_named_FF_reliance, by = "state_name")
# # 5. Plot the map
# ggplot(map_df_FF_reliance, aes(x = long, y = lat, group = group)) +
#   geom_polygon(aes(fill = value), color = "white", linewidth = 0.2) +
#   coord_fixed(1.3) +
#   scale_fill_viridis_c(option = "C",
#                        limits = c(0, 1)
#   ) +
#   labs(
#     title = paste("Electricity Generation Reliance on FF by state -", scen_select_FF, "year", year_select_FF),
#     fill  = "Value (EJ)"
#   ) +
#   theme_void() +
#   theme(
#     legend.position = "right",
#     plot.title = element_text(hjust = 0.5)
#   )
#
# ## Data frame Comparing National Rankings
# # Start by selecting the years to compare
# start_year <- 2020
# end_year   <- 2050
# # filter fossil fuel reliance for elec gen for the 2 comparison years, and calculate ranks
# elec_ff_reliance_rank_two_years <- elec_ff_reliance_df %>%
#   select(-c("FF4_elec_value","energy4_elec_total_value")) %>%
#   rename(value = "elec_ff_reliance")%>%
#   filter(year %in% c(start_year, end_year)) %>%
#   group_by(scenario, year) %>%
#   mutate(
#     rank = rank(-value, ties.method = "min")  # descending: largest value gets rank 1
#   ) %>%
#   ungroup()
#
# # calculate how the rank has changed from the start year to end year
# rank_change_elec_ff_reliance <- elec_ff_reliance_rank_two_years %>%
#   group_by(scenario, region) %>%
#   summarize(
#     rank_start = rank[year == start_year],
#     rank_end   = rank[year == end_year],
#     .groups    = "drop"
#   ) %>%
#   mutate(rank_diff = rank_start - rank_end)
#
# # visualization for the change "rank" for 1 scenario
# scenario_sel <- "rcp45cooler_ssp3"
# rank_change_elec_ff_reliance %>%
#   filter(scenario == scenario_sel) %>%
#   ggplot(aes(x = reorder(region, rank_diff),
#              y = rank_diff)) +
#   geom_col() +
#   coord_flip() +
#   labs(
#     title = paste("Change in Electricity Generation Reliance on FF rank,", scenario_sel,
#                   "from", start_year, "to", end_year),
#     x = "State (region)",
#     y = "Rank change (start - end)"
#   ) +
#   theme_minimal()
#
# # Looking across scenarios at average and variability of rank diff per region:
# rank_change_elec_ff_reliance_summary <- rank_change_elec_ff_reliance %>%
#   group_by(region) %>%
#   summarize(
#     mean_rank_diff = mean(rank_diff, na.rm = TRUE),
#     sd_rank_diff   = sd(rank_diff, na.rm = TRUE),
#     min_rank_diff  = min(rank_diff, na.rm = TRUE),
#     max_rank_diff  = max(rank_diff, na.rm = TRUE),
#     n_scenarios    = n(),
#     .groups        = "drop"
#   )
#
#
# # consistency of direction (gainers vs losers)
# rank_change_elec_ff_reliance_direction <- rank_change_elec_ff_reliance %>%
#   group_by(region) %>%
#   summarize(
#     n_up   = sum(rank_diff > 0, na.rm = TRUE),  # # scenarios where rank improved (moved up)
#     n_down = sum(rank_diff < 0, na.rm = TRUE),  # # where rank worsened
#     n_zero = sum(rank_diff == 0, na.rm = TRUE),
#     .groups = "drop"
#   )
#
# # Putting all the info into 1
# rank_change_elec_ff_reliance_all <- rank_change_elec_ff_reliance_summary %>%
#   left_join(rank_change_elec_ff_reliance_direction, by = "region")
#
# # Visualizing this info:
# ggplot(rank_change_elec_ff_reliance_all,
#        aes(x = mean_rank_diff,
#            y = sd_rank_diff,
#            label = region)) +
#   geom_point() +
#   geom_hline(yintercept = 0, linetype = "dashed", color = "grey60") +
#   geom_vline(xintercept = 0, linetype = "dashed", color = "grey60") +
#   geom_text(size = 3, vjust = -0.5) +
#   labs(
#     title = paste("State rank change in Electricity Generation reliance on FF, across scenarios",
#                   "(from", start_year, "to", end_year, ")"),
#     x = "Mean rank change (start - end, negative = moves down)",
#     y = "SD of rank change across scenarios"
#   ) +
#   theme_minimal()
#
#
# #### Plot Sankeys ----
# source("./R/0_functions.R")
# library(plotly)
# # load from pre-processed file
# combo_grp <- read_parquet("gcam_usa_energy.parquet")
# nodes     <- read_parquet("gcam_usa_energy_nodes.parquet")
#
# DISPLAY_LEVEL <- 3  # TODO: remove after testing; lower value less detail
# SCENARIO      <- "rcp45hotter_ssp5"
# FILTER_YEARS  <- 2030
# plot_grp <- combo_grp %>%
#   filter(scenario %in% SCENARIO, year %in% FILTER_YEARS, level %in% c(DISPLAY_LEVEL, 0))
#
# # Usage: single state plotting
# plot_sankey(plot_grp, nodes,
#             paste0("Level ", DISPLAY_LEVEL, " energy flows view"),
#             reg = "WA",
#             yr = FILTER_YEARS,
#             scen = SCENARIO,
#             animate = F)
#
