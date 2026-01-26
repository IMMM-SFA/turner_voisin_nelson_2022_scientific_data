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
#   - data/HILARRI_v1_1/ - provides HUC12 (and thus HUC4) for each plant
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
#   - [TODO: Describe how representative gauges were selected]
#   - [TODO: Document any HUC4s with poor gauge coverage]
#   - [TODO: Explain gap-filling logic for missing flow years]
#
# Authors: Sean Turner (sean.turner@pnnl.gov)
#          Cameron Bracken (cameron.bracken@pnnl.gov)
#
# Version History:
#   v1.0   - ST - Original version
#   v1.2.1 - CB - Oct 2023 update
#   v1.3.0 - CB - May 2024 update
#   v1.4.0 - CB - Jan 2026 update extending through 2024
#
# Data Sources:
#   - USGS NWIS: https://waterdata.usgs.gov/nwis
#   - HILARRI: https://doi.org/10.21951/HILARRI/1781642
# ==============================================================================

# %% Libraries and options
library(dataRetrieval)
library(tidyverse)
library(readxl)

options(
  readr.show_progress = FALSE,
  readr.show_col_types = FALSE
)

# %% File paths and settings
start_year = 2001
end_year = 2024

hilarri_file = "data/HILARRI_v1_1/HILARRI_v1_1_Public_SubsetHydropowerDams_Plants.csv"
eha_file = "data/ORNL_EHAHydro_Plant_FY2023_rev/ORNL_EHAHydroPlant_FY2023_rev.xlsx"
release_fractions_file = "output/Output_2a_release_fractions.csv"
usgs_huc4_file = "data/USGS_00060_HUC4.csv"
output_file = "output/Output_2b_huc4_fractions.csv"

# %% Load HILARRI database
HILARRI =
  read_csv(hilarri_file) |>
  filter(!is.na(eha_ptid))

# %% Get HUC4 for plants not in HILARRI
additional_HUC =
  read_xlsx(eha_file, sheet = "Operational") |>
  filter(!(EHA_PtID %in% HILARRI$eha_ptid), !is.na(HUC)) |>
  # HUCs in the 2022 and 2023 data are formatted as numbers not text
  # so we have to pull some funny business to prevent scientific notation
  # getting converted to text and to preserve the leading zeros
  mutate(HUC = format(HUC, scientific = FALSE)) |>
  mutate(HUC = gsub(" ", "0", HUC)) |>
  mutate(HUC4 = substr(HUC, 1, 4)) |>
  select(eha_ptid = EHA_PtID, HUC4) |>
  unique()

# %% Get EHA IDs for plants that have release data
release_based_cases =
  read_csv(release_fractions_file) |>
  split(f = ~eha_ptid) |>
  map_dfr(function(plant) {
    na_per_year =
      plant |>
      mutate(is_na = is.na(fraction)) |>
      group_by(year) |>
      summarise(na_per_year = sum(is_na))

    if (any(na_per_year[["na_per_year"]])) {
      message(plant$eha_ptid[1])
      return(tibble())
    }

    return(plant)
  }) |>
  pull(eha_ptid) |>
  unique()

# %% Get HUC4 and remove cases where reservoir release have it covered
plants_to_disag_with_flow =
  HILARRI |>
  mutate(HUC4 = substr(huc_12, 1, 4)) |>
  select(eha_ptid, HUC4) |>
  bind_rows(additional_HUC) |>
  filter(!eha_ptid %in% release_based_cases)

# %% Create year-month sequence
year_month_seq =
  expand.grid(
    year = start_year:end_year,
    month = factor(month.abb, levels = month.abb, ordered = TRUE)
  )

# %% Pull USGS data for each HUC4
HUC4_average_flows_all =
  read_csv(usgs_huc4_file) |>
  select(HUC4, USGS_ID) |>
  pmap_dfr(function(HUC4, USGS_ID) {
    message(HUC4)
    message(USGS_ID)

    data_dl =
      dataRetrieval::readNWISdata(
        sites = USGS_ID,
        service = "dv",
        parameterCd = "00060",
        asDateTime = FALSE,
        startDate = paste0(start_year, "-01-01"),
        endDate = paste0(end_year, "-12-31")
      )

    data_dl |>
      as_tibble() |>
      select(
        av_flow_cfs = X_00060_00003,
        date = dateTime
      ) |>
      mutate(day = day(date), month = month(date, label = TRUE), year = year(date)) |>
      mutate(flow_cfs_Q90 = quantile(av_flow_cfs, 0.9, na.rm = TRUE)) |>
      mutate(flow_cfs_capped = if_else(av_flow_cfs > flow_cfs_Q90, flow_cfs_Q90, av_flow_cfs)) |>
      group_by(day, month, year) |>
      summarise(av_flow_cfs = mean(av_flow_cfs, na.rm = TRUE), .groups = "drop") |>
      group_by(month, year) |>
      summarise(av_flow_cfs = mean(av_flow_cfs, na.rm = TRUE), .groups = "drop") |>
      right_join(year_month_seq, by = c("month", "year")) |>
      mutate(HUC4 = as.character(!!HUC4), USGS_ID = !!USGS_ID)
  })

# %% Calculate flow-based fractions
initial_fractions =
  plants_to_disag_with_flow |>
  left_join(
    HUC4_average_flows_all |>
      group_by(year, HUC4) |>
      arrange(HUC4, year, month) |>
      mutate(fraction = av_flow_cfs / sum(av_flow_cfs)) |>
      ungroup() |>
      select(year, month, HUC4, fraction),
    relationship = "many-to-many",
    by = join_by(HUC4)
  ) |>
  select(-HUC4) |>
  group_by(eha_ptid, year) |>
  mutate(
    fraction = if_else(fraction == 0, 0.005, fraction),
    fraction = fraction / sum(fraction)
  ) |>
  ungroup()

# %% Fill missing fractions with monthly averages
# If any of the fractions are missing, replace the missing value with an average
# of the values from that same month in other years
fractions_final =
  initial_fractions |>
  split(f = ~eha_ptid) |>
  map_dfr(function(site) {
    if (!any(is.na(site[["fraction"]]))) {
      return(site)
    }

    replacement_fractions =
      site |>
      group_by(month) |>
      summarise(fraction = mean(fraction, na.rm = TRUE)) |>
      mutate(fraction = fraction / sum(fraction))

    site |>
      split(f = ~year) |>
      map_dfr(function(yr) {
        if (!any(is.na(yr$fraction))) {
          return(yr)
        }

        yr$fraction = replacement_fractions$fraction
        return(yr)
      })
  })

# %% Write output
fractions_final |>
  write_csv(output_file)

# %% Identify problem sites (for diagnostics)
problem_sites =
  HUC4_average_flows_all |>
  filter(is.na(av_flow_cfs)) |>
  pull(HUC4) |>
  unique()
