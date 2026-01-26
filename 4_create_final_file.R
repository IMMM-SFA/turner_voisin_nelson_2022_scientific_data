# ==============================================================================
# Script: 4_create_final_file.R
# Project: RectifHyd - Rectified Hydropower Generation Dataset
# ==============================================================================
#
# Purpose:
#   Create the final versioned RectifHyd dataset by renaming columns to use
#   "RectifHyd" branding and selecting the final output columns. Also generates
#   diagnostic plots comparing versions.
#
# Inputs:
#   - RectifHyd_Q90_Spill_smoothed_SMOOTH_update_2024.csv (from script 3)
#
# Outputs:
#   - RectifHyd_v1.4.csv - final versioned dataset
#   - rectifhyd_diag.pdf - diagnostic plots comparing to previous versions
#
# Output Columns:
#   - EIA_ID: EIA plant identifier
#   - plant: Plant name
#   - state: Two-letter state code
#   - year, month: Time period
#   - EIA_obs_freq: EIA reporting frequency (M=monthly, A=annual)
#   - RectifHyd_method: Disaggregation method (release, huc4, NO FLOW DATA)
#   - EIA_fraction, EIA_MWh: Original EIA values
#   - RectifHyd_fraction, RectifHyd_MWh: Rectified values
#   - recommended_data: Which dataset to use (RectifHyd or EIA-923)
#   - smoothed: Whether smoothing was applied
#   - scaled: Whether scaling was applied (rare)
#   - imputed: Whether EIA monthly values were imputed
#
# Notes:
#   - Version comparison plots help identify changes between releases
#   - [TODO: Document versioning scheme and release notes]
#
# Authors: Sean Turner (sean.turner@pnnl.gov)
#          Cameron Bracken (cameron.bracken@pnnl.gov)
#
# Version History:
#   v1.0.0 - Original version
#   v1.2.1 - Oct 2023 update
#   v1.3.0 - May 2024 update
#   v1.4.0 - Jan 2026 update with 2024 data
# ==============================================================================

# %% Libraries
library(tidyverse)
library(glue)
s = glue::glue
library(paletteer)

# %% File paths and settings
input_file = "output/RectifHyd_Q90_Spill_smoothed_update_2024.csv"
output_file = "output/RectifHyd_v1.4.csv"


# %% Check data consistency
read_csv(input_file) |>
  group_by(EIA_ID, year) |>
  summarise(
    EIA = sum(EIA_MWh),
    RectifHyd = sum(hydro923plus_MWh),
    .groups = "drop"
  ) |>
  mutate(x = abs((RectifHyd - EIA) / EIA)) |>
  arrange(-x) |>
  print(n = 10)

# %% Create final RectifHyd dataset
rectifhyd =
  read_csv(input_file) |>
  rename(
    RectifHyd_fraction = hydro923plus_fraction,
    RectifHyd_method = hydro923plus_method,
    RectifHyd_MWh = hydro923plus_MWh
  ) |>
  select(
    EIA_ID,
    plant,
    state,
    year,
    month,
    EIA_obs_freq,
    RectifHyd_method,
    EIA_fraction,
    EIA_MWh,
    RectifHyd_fraction,
    RectifHyd_MWh,
    recommended_data,
    smoothed,
    scaled,
    imputed
  ) |>
  mutate(
    recommended_data = if_else(recommended_data == "hydro923plus", "RectifHyd", recommended_data)
  ) |>
  mutate(
    EIA_ID = as.integer(EIA_ID),
    year = as.integer(year)
  ) |>
  rename_all(tolower) |>
  mutate(across(where(is.double), \(x) round(x, 4)))

# %% Write output
rectifhyd |>
  write_csv(output_file)

message('Wrote final Rectifhyd file: ', output_file)

# %% Diagnostic: version comparison plots
rectifhyd_long =
  bind_rows(
    read_csv(output_file) |> rename_all(tolower) |> mutate(version = "1.4.0"),
    read_csv(prev_version_file) |> rename_all(tolower) |> mutate(version = "1.3.0"),
    read_csv(older_version_file) |> rename_all(tolower) |> mutate(version = "1.2.1"),
    read_csv(original_version_file, comment = '##') |>
      rename_all(tolower) |>
      mutate(version = "1.0.1")
  ) |>
  mutate(
    imputed = ifelse(is.na(imputed) | version == '1.0.1' | version == '1.0.1', FALSE, imputed)
  ) |>
  mutate(
    data_source = case_when(
      recommended_data == 'RectifHyd' & !imputed ~ s(
        'RectifHyd_{version}_{rectifhyd_method}_imputed'
      ),
      recommended_data == 'RectifHyd' & imputed ~ s('RectifHyd_{version}_{rectifhyd_method}'),
      recommended_data == 'EIA-923' & imputed ~ s('EIA-923_{version}')
    )
  )


rectifhyd_version_comparison_plot(rectifhyd_long, diag_plot_file, random_subsample = 20)


# %% Diagnostic: data source comparison
rectifhyd_long |>
  mutate(
    recommended_source = ifelse(
      recommended_data == 'EIA-923',
      'EIA-923',
      s('{recommended_data}_{rectifhyd_method}')
    )
  ) |>
  group_by(version, recommended_source) |>
  count() |>
  group_by(version) |>
  mutate(percent = 100 * n / sum(n)) |>
  ggplot() +
  geom_bar(aes(version, percent, fill = recommended_source), stat = 'identity') +
  theme_classic() +
  theme_sub_legend(position = 'bottom') +
  labs(
    y = '% of total data points',
    x = 'RectifHyd Version',
    title = 'Recomended data sources for each RectifHyd Version'
  )
ggsave('plots/data_source_comparison.pdf')
