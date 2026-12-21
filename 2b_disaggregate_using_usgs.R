# ==============================================================================
# Script: 2b_disaggregate_using_usgs.R
# Project: RectifHyd - Rectified Hydropower Generation Dataset
# ==============================================================================
#
# Purpose:
#   Compute monthly generation fractions using representative USGS streamflow
#   gauges for each HUC4 watershed. This is a fallback method for plants that
#   lack direct release data (from script 2a). The assumption is that plants
#   in the same watershed experience similar seasonal flow patterns.
#
# Inputs:
#   - data/USGS_00060_HUC4.csv - representative USGS gauge for each HUC4
#   - data/HILARRI_v3.csv - provides HUC12 (and thus HUC4) for each plant
#   - ORNL EHA database - HUC codes for plants not in HILARRI
#   - Output_2a_release_fractions.csv - to exclude plants already covered
#
# Outputs:
#   - Output_2b_huc4_fractions.csv - monthly fractions for remaining plants
#
# Key Processing Steps:
#   1. Identify plants NOT covered by release-based fractions (from 2a)
#   2. Get HUC4 for each plant from HILARRI or EHA
#   3. Download monthly mean flow from representative USGS gauge per HUC4
#   4. Compute monthly fraction = month_flow / annual_flow
#   5. Fill missing years with climatological monthly averages
#
# Notes:
#   - HUC4 method assumes watershed-scale flow patterns apply to all plants
#   - Representative gauges were manually selected per HUC4 (see USGS_00060_HUC4.csv)
#   - Missing flow years are filled with climatological monthly averages
#
# Authors: Sean Turner (sean.turner@pnnl.gov)
#          Cameron Bracken (cameron.bracken@pnnl.gov)
#
# Version History:
#   v1.0   - ST - Original version
#   v1.2.1 - CB - Oct 2023 update
#   v1.3.0 - CB - May 2024 update
#   v1.4.0 - CB - Jan 2026 update extending through 2024
#   v1.4.1 - CB - Dec 2026 bug fixes (HILARRI NA parsing, HUC4 padding, partial-period
#                 release fallback for post-2020 ResOpsUS, safe month join, local cache)
#   v1.5.0 - CB - Dec 2026 final release extending through 2025
#
# Data Sources:
#   - USGS NWIS: https://waterdata.usgs.gov/nwis
#   - HILARRI: https://doi.org/10.21951/HILARRI/2474802
# ==============================================================================

# %% Libraries and options
library(conflicted)
conflicted::conflicts_prefer(dplyr::filter)
library(dataRetrieval)
library(tidyverse)
library(readxl)
source("utilities.R")

options(
  readr.show_progress = FALSE,
  readr.show_col_types = FALSE,
  pillar.width = 1000
)

# %% File paths and settings
start_year <- 2001
end_year <- 2025

hilarri_file <- "data/HILARRI_v3.csv"
eha_file <- "data/ORNL_EHAHydroPlant_PublicFY2024.xlsx"
release_fractions_file <- "output/Output_2a_release_fractions.csv"
usgs_huc4_file <- "data/USGS_00060_HUC4.csv"
usgs_cache_dir <- "data/usgs_huc4"
output_file <- "output/Output_2b_huc4_fractions.csv"

dir.create(usgs_cache_dir, showWarnings = FALSE, recursive = TRUE)

# %% Load HILARRI database
hilarri <-
  read_csv(hilarri_file, na = c("", "NA", "-9999")) |>
  filter(!is.na(eha_ptid))

# %% Get huc4 for plants not in HILARRI
additional_huc <-
  read_xlsx(eha_file, sheet = "Operational") |>
  filter(!(EHA_PtID %in% hilarri$eha_ptid), !is.na(HUC)) |>
  # HUCs in EHA are stored as numeric (dropping leading zeros on 11-digit HUCs)
  mutate(
    huc = str_pad(
      format(HUC, scientific = FALSE, trim = TRUE),
      width = 12,
      side = "left",
      pad = "0"
    ),
    huc4 = substr(huc, 1, 4)
  ) |>
  select(eha_ptid = EHA_PtID, huc4) |>
  unique()

# %% Get EHA IDs for plants with COMPLETE release coverage across all years
# Plants with only partial coverage (e.g. ResOpsUS ending in 2020) are kept here
# so script 3 can fall back to HUC4 fractions for uncovered years.
expected_months <- 12L * length(start_year:end_year)

release_based_cases <-
  read_csv(release_fractions_file) |>
  filter(year %in% start_year:end_year, !is.na(eha_ptid)) |>
  group_by(eha_ptid) |>
  summarise(
    n_valid = sum(!is.na(fraction)),
    .groups = "drop"
  ) |>
  filter(n_valid >= expected_months) |>
  pull(eha_ptid) |>
  unique()

# %% Get huc4 and remove cases where reservoir release have it covered
plants_to_disag_with_flow <-
  hilarri |>
  mutate(huc4 = substr(huc_12, 1, 4)) |>
  select(eha_ptid, huc4) |>
  bind_rows(additional_huc) |>
  distinct(eha_ptid, .keep_all = TRUE) |>
  filter(!eha_ptid %in% release_based_cases)

# %% Create year-month sequence
year_month_seq <-
  expand.grid(
    year = start_year:end_year,
    month = factor(month.abb, levels = month.abb, ordered = TRUE)
  )

# %% Pull USGS data for each huc4
huc4_average_flows_all <-
  read_csv(usgs_huc4_file) |>
  select(huc4, usgs_id) |>
  pmap_dfr(function(huc4, usgs_id) {
    message(huc4, " - ", usgs_id)

    date_end_target <- paste0(end_year, "-12-31")
    cache_fn <- file.path(
      usgs_cache_dir,
      paste0(huc4, "_", usgs_id, "_", start_year, "_", end_year, ".csv")
    )

    if (file.exists(cache_fn)) {
      daily_df = read_csv(cache_fn, show_col_types = FALSE)
    } else {
      daily_df =
        get_usgs(
          site_no = str_pad(as.character(usgs_id), width = 8, side = "left", pad = "0"),
          date_start = paste0(start_year, "-01-01"),
          date_end = date_end_target
        ) |>
        rename(av_flow_cfs = value)

      write_csv(daily_df, cache_fn)
    }

    daily_df |>
      filter(date >= as.Date(paste0(start_year, "-01-01")), date <= as.Date(date_end_target)) |>
      mutate(
        av_flow_cfs = if_else(av_flow_cfs < 0, 0, av_flow_cfs),
        day = day(date),
        month = month(date, label = TRUE),
        year = year(date)
      ) |>
      mutate(flow_cfs_q90 = quantile(av_flow_cfs, 0.9, na.rm = TRUE)) |>
      mutate(av_flow_cfs = if_else(av_flow_cfs > flow_cfs_q90, flow_cfs_q90, av_flow_cfs)) |>
      group_by(day, month, year) |>
      summarise(av_flow_cfs = mean(av_flow_cfs, na.rm = TRUE), .groups = "drop") |>
      group_by(month, year) |>
      summarise(av_flow_cfs = mean(av_flow_cfs, na.rm = TRUE), .groups = "drop") |>
      right_join(year_month_seq, by = c("month", "year")) |>
      mutate(huc4 = as.character(!!huc4), usgs_id = !!usgs_id)
  })

# %% Calculate flow-based fractions
initial_fractions <-
  plants_to_disag_with_flow |>
  left_join(
    huc4_average_flows_all |>
      group_by(year, huc4) |>
      arrange(huc4, year, month) |>
      mutate(fraction = av_flow_cfs / sum(av_flow_cfs)) |>
      ungroup() |>
      select(year, month, huc4, fraction),
    relationship = "many-to-many",
    by = join_by(huc4)
  ) |>
  select(-huc4) |>
  group_by(eha_ptid, year) |>
  mutate(
    fraction = if_else(fraction == 0, 0.005, fraction),
    fraction = fraction / sum(fraction)
  ) |>
  ungroup()

# %% Fill missing fractions with monthly averages
# If any of the fractions are missing, replace the missing value with an average
# of the values from that same month in other years
fractions_final <-
  initial_fractions |>
  split(f = ~eha_ptid) |>
  map_dfr(function(site) {
    if (!any(is.na(site[["fraction"]]))) {
      return(site)
    }

    replacement_fractions <-
      site |>
      group_by(month) |>
      summarise(replacement = mean(fraction, na.rm = TRUE), .groups = "drop") |>
      mutate(replacement = replacement / sum(replacement))

    site |>
      split(f = ~year) |>
      map_dfr(function(yr) {
        if (!any(is.na(yr$fraction))) {
          return(yr)
        }

        yr |>
          left_join(replacement_fractions, by = "month") |>
          mutate(fraction = replacement) |>
          select(-replacement)
      })
  })

# %% Write output
fractions_final |>
  write_csv(output_file)

# %% Identify problem sites (for diagnostics)
problem_sites <-
  huc4_average_flows_all |>
  filter(is.na(av_flow_cfs)) |>
  pull(huc4) |>
  unique()
