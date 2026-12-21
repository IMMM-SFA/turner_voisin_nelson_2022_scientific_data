# ==============================================================================
# RectifHyd: 2a_disaggregate_using_release.R
# ==============================================================================
#
# Purpose:
#   Compute monthly generation fractions using reservoir release data. This is
#   the preferred disaggregation method where release data is available, as it
#   directly reflects turbine flow. Uses two data sources:
#     1. Gauge-based flow data (from script 1b) - highest priority
#     2. ResOpsUS reservoir releases - fallback for plants with reservoirs
#
# Inputs:
#   - data/flow/proc/flow_all_td.csv - gauge-based daily flow (from 1b)
#   - data/ResOpsUS/time_series_all/ - ResOpsUS reservoir release time series
#   - data/HILARRI_v3.csv - links GRAND reservoir IDs to EHA plant IDs
#   - ORNL EHA database - plant reference data
#
# Outputs:
#   - Output_2a_release_fractions.csv - monthly fractions for ~180 plants
#   - plots/resops.png - diagnostic plot showing imputed values
#
# Key Processing Steps:
#   1. Load HILARRI to map EHA plants to GRAND reservoir IDs
#   2. For each reservoir in ResOpsUS, compute monthly mean release
#   3. Cap releases at Q90 to reduce influence of spill events
#   4. Use missRanger to impute gaps in release records
#   5. Compute monthly fraction = month_release / annual_release
#   6. Merge with gauge-based fractions (gauge data takes priority)
#
# Notes:
#   - Direct observations of turbine flow are the best proxy and preferred if available
#     - The best gage based data has already been selected in the 2a script
#   - ResOpsUS outflow data is used but it largely ends in 2020; gauge data extends further
#     - Total outflow data is imputed to fill in missing values, which may degrade the quality
#   - Total outflow is capped at the 90th percentile to account for spill during high flow
#   - Disaggregation fractions (aka proportions, or monthly weights) are computed as:
#          monthly_fraction = month_release / annual_release
#
# Authors: Sean Turner (sean.turner@pnnl.gov)
#          Cameron Bracken (cameron.bracken@pnnl.gov)
#
# Version History:
#   v1.0   - ST - Original version
#   v1.2.1 - CB - Oct 2023 update
#   v1.3.0 - CB - May 2024 update
#   v1.4.0 - CB - Jan 2026 update extending through 2024
#               - Update to HILARRI v3
#               - Code cleanup
#               - Track the data sources better through the pipeline
#   v1.4.1 - CB - Dec 2026 bug fixes
#               - Fix HILARRI NA parsing, drop NA eha_ptid rows, preserve multi-powerhouse dams
#               - Restrict ResOpsUS to 2001-2020 so post-2020 years fall back to HUC4 flow
#               - Clamp negative gauge flows and apply Q90 spill cap to total plant outflow
#   v1.5.0 - CB - Dec 2026 final release extending through 2025
#
# Data Sources:
#   - HILARRI: https://doi.org/10.21951/HILARRI/2474802
#   - ResOpsUS: https://doi.org/10.5281/zenodo.5893641
# ==============================================================================

# %% Libraries and options
library(conflicted)
conflicted::conflicts_prefer(dplyr::filter)
library(starfit)
library(tidyverse)
library(missRanger)

options(
  readr.show_progress = FALSE,
  readr.show_col_types = FALSE,
  pillar.width = 1000
)

# %% File paths and settings
# ResOpsUS largely ends in 2020; restrict ResOpsUS to 2001-2020 so 2021+ falls back to HUC4
output_years <- 2001:2025
resops_years <- intersect(output_years, 2001:2020)
seed <- 42

eha_file <- "data/ORNL_EHAHydroPlant_PublicFY2024.xlsx"
hilarri_file <- "data/HILARRI_v3.csv"
resops_dir <- "data/ResOpsUS"
flow_file <- "data/flow/proc/flow_all_td.csv"
output_file <- "output/Output_2a_release_fractions.csv"
plot_file <- "plots/resops.png"

# %% Load EHA data to map EIA ID to EHA ID
eha <-
  readxl::read_xlsx(eha_file, sheet = "Operational") |>
  select(eia_id = EIA_PtID, eha_ptid = EHA_PtID) |>
  mutate(eia_id = as.integer(eia_id)) |>
  filter(!is.na(eia_id)) |>
  filter(!eia_id %in% (pick(everything()) |> filter(duplicated(eia_id)) |> pull(eia_id)))

# %% Load HILARRI data
hilarri <-
  read_csv(hilarri_file, na = c("", "NA", "-9999")) |>
  drop_na(grand_id, eha_ptid) |>
  mutate(grand_id = as.character(grand_id))

grand_to_eha <-
  hilarri |>
  select(eha_ptid, grand_id) |>
  distinct(eha_ptid, .keep_all = TRUE)

grand_in_ResOpsUS <-
  list.files(file.path(resops_dir, "time_series_all")) |>
  substr(10, nchar(list.files(file.path(resops_dir, "time_series_all"))) - 4) |>
  as.integer()

# %% Pull in ResOpsUS release data
resops_release_data <-
  grand_to_eha |>
  pull(grand_id) |>
  unique() |>
  map(
    function(grand) {
      if (!grand %in% grand_in_ResOpsUS) {
        return(tibble())
      }

      release_data <-
        read_reservoir_data(USRDATS_path = resops_dir, dam_id = grand) |>
        mutate(
          year = year(date),
          month = month(date)
        ) |>
        filter(year %in% resops_years) |>
        mutate(r_cumecs_Q90 = quantile(r_cumecs, 0.9, na.rm = TRUE)) |>
        # TODO find a better way to do this
        mutate(r_cumecs_capped = if_else(r_cumecs > r_cumecs_Q90, r_cumecs_Q90, r_cumecs)) |>
        mutate(r_cumecs_capped = ifelse(r_cumecs_capped < 0, 0, r_cumecs_capped)) |>
        group_by(year, month) |>
        summarise(
          av_release_cumecs = mean(r_cumecs_capped, na.rm = TRUE),
          .groups = "drop"
        )

      release_data_full_period <-
        expand.grid(
          month = 1:12,
          year = resops_years
        ) |>
        left_join(release_data, by = c("month", "year"))

      # filter for cases with significant gaps (< 5 years of data)
      if (release_data_full_period |> na.omit() |> nrow() < 12 * 5) {
        return(tibble())
      }

      return(release_data_full_period |> mutate(grand_id = !!grand))
    },
    .progress = TRUE
  ) |>
  bind_rows()

# %% Impute missing data (internal gaps within 2001-2020 only)
set.seed(seed)
resops_release_fraction_filled <-
  resops_release_data |>
  pivot_wider(id_cols = c(month, year), names_from = grand_id, values_from = av_release_cumecs) |>
  missRanger(seed = seed) |>
  pivot_longer(-c(year, month), names_to = "grand_id", values_to = "fraction") |>
  group_by(grand_id, year) |>
  mutate(fraction = fraction / sum(fraction)) |>
  na.omit() |>
  left_join(
    resops_release_data |>
      filter(is.na(av_release_cumecs)) |>
      select(-av_release_cumecs) |>
      mutate(
        imputed = TRUE,
        grand_id = as.character(grand_id)
      ),
    by = join_by(month, year, grand_id)
  ) |>
  ungroup() |>
  left_join(grand_to_eha, by = "grand_id", relationship = "many-to-many") |>
  filter(!is.na(eha_ptid)) |>
  select(eha_ptid, year, month, fraction, imputed)

# %% Diagnostic plot showing imputed data
p_resops <-
  resops_release_fraction_filled |>
  mutate(date = ISOdate(year, month, 1)) |>
  ggplot() +
  geom_line(aes(date, fraction)) +
  facet_wrap(~eha_ptid) +
  geom_line(
    aes(date, fraction),
    color = "red",
    data = resops_release_fraction_filled |>
      mutate(date = ISOdate(year, month, 1)) |>
      filter(imputed == TRUE)
  ) +
  theme_bw() +
  scale_x_datetime(date_labels = "%y") +
  labs(x = "Year", y = "Release Fraction")

p_resops
ggsave(plot_file, p_resops, width = 16, height = 12)

# %% Load gauge-based release data
gauge_flow_fraction <-
  read_csv(flow_file) |>
  mutate(
    year = year(date),
    month = month(date),
    value = if_else(value < 0, 0, value)
  ) |>
  filter(year %in% output_years) |>
  # Cap total plant outflow at Q90 to reduce influence of spill events
  group_by(eia_id) |>
  mutate(
    q90 = quantile(value, 0.9, na.rm = TRUE),
    value = if_else(flow_cat == "total" & value > q90, q90, value)
  ) |>
  ungroup() |>
  group_by(eia_id, year, month, release_type = flow_cat) |>
  summarise(value = mean(value, na.rm = TRUE), .groups = "drop") |>
  group_by(eia_id, year) |>
  mutate(
    fraction = value / sum(value),
    # the fraction will be NaN in years where all the values are 0,
    # so replace those fractions with zero, its not many points
    fraction = ifelse(is.na(fraction), 0, fraction)
  ) |>
  ungroup() |>
  left_join(eha, by = "eia_id") |>
  filter(!is.na(eha_ptid)) |>
  select(eha_ptid, release_type, year, month, fraction) |>
  mutate(
    release_type = case_when(
      release_type == 'turbine' ~ 'turbine_release',
      release_type == 'representative' ~ 'representative_gage',
      release_type == 'total' ~ 'total_plant_outflow',
      release_type == 'basin' ~ 'basin_outlet',
      .default = release_type
    )
  )

# %% Combine release fractions (prefer gauge-based over ResOpsUS)
release_based_fractions <-
  gauge_flow_fraction |>
  full_join(
    resops_release_fraction_filled |> select(-imputed),
    by = join_by(eha_ptid, year, month),
    suffix = c('_release', '_resops')
  ) |>
  mutate(
    fraction = case_when(
      !is.na(fraction_release) ~ fraction_release,
      !is.na(fraction_resops) ~ fraction_resops,
      .default = NA
    )
  ) |>
  mutate(
    release_fraction_type = case_when(
      !is.na(fraction_release) ~ release_type,
      !is.na(fraction_resops) ~ 'resops',
      .default = NA_character_
    )
  ) |>
  select(-fraction_release, -fraction_resops) |>
  filter(!is.na(eha_ptid)) |>
  group_by(eha_ptid, year) |>
  # fix for a year of all 0 fractions
  mutate(
    fraction = if_else(fraction == 0, 0.005, fraction),
    fraction = fraction / sum(fraction),
    month = month.abb[month]
  ) |>
  ungroup()

# %% Write output
release_based_fractions |>
  write_csv(output_file)
