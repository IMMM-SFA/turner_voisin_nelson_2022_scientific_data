# ==============================================================================
# RectifHyd: 4_create_final_file.R
# ==============================================================================
#
# Purpose:
#   Create the final versioned RectifHyd dataset by renaming columns to use
#   "RectifHyd" branding and selecting the final output columns. Also generates
#   diagnostic plots comparing versions.
#
# Inputs:
#   - RectifHyd_Q90_Spill_smoothed_yyyy.csv (from script 3)
#
# Outputs:
#   - output/RectifHyd_v1.x.csv - final versioned dataset
#   - plots/rectifhyd_diag.pdf - diagnostic plots comparing to previous versions
#
# Output Columns:
#   - eia_id: EIA plant identifier
#   - plant: Plant name
#   - state: Two-letter state code
#   - year, month: Time period
#   - eia_obs_freq: EIA reporting frequency (M=monthly, A=annual)
#   - rectifhyd_method: Disaggregation method (release, huc4, NO FLOW DATA)
#   - eia_fraction, eia_mwh: Original EIA values
#   - rectifhyd_fraction, rectifhyd_mwh: Rectified values
#   - recommended_data: Which dataset to use (rectifhyd or EIA-923)
#   - smoothed: Whether smoothing was applied
#   - scaled: Whether scaling was applied (rare)
#   - imputed: Whether EIA monthly values were imputed
#
# Notes:
#   - Version comparison plots help identify changes between releases
#   - [TODO: Document versioning scheme and release notes]
#
# Authors: Sean Turner
#          Cameron Bracken (cameron.bracken@pnnl.gov)
#
# Version History:
#   v1.0.0 - ST - Original version
#   v1.2.1 - CB - Oct 2023 update extending through 2022
#   v1.3.0 - CB - May 2024 update for new disaggregation sources
#   v1.4.0 - CB - Jan 2026 update extending through 2024
#               - Clean up code
#               - Add more diagnostic plots
# ==============================================================================

# %% Libraries
library(conflicted)
conflicted::conflicts_prefer(dplyr::filter)
library(tidyverse)
library(glue)
s = glue::glue
library(paletteer)

source('utilities.R')

options(
  readr.show_progress = FALSE,
  readr.show_col_types = FALSE,
  pillar.width = 1000
)

# %% File paths and settings
input_file = "output/RectifHyd_Q90_Spill_smoothed_update_2024.csv"
output_file = "output/RectifHyd_v1.4.csv"

# Files for version comparison (adjust paths as needed)
current_version = "output/RectifHyd_v1.4.csv"
prev_version_file = "previous_versions/RectifHyd_v1.3.csv"
older_version_file = "previous_versions/RectifHyd_v1.2.1.csv"
original_version_file = "previous_versions/RectifHyd_v1.0.csv"

version_compare_plot_file = "plots/rectifhyd_version_comparison.pdf"


# %% Check data consistency
rectifhyd_prelim = read_csv(input_file)

message('Years with large differences from EIA')
rectifhyd_prelim |>
  group_by(eia_id, year) |>
  summarise(
    eia = sum(eia_mwh),
    rectifhyd = sum(rectifhyd_mwh),
    .groups = "drop"
  ) |>
  mutate(x = abs((rectifhyd - eia) / eia)) |>
  arrange(-x) |>
  filter(x > 10) |>
  print()

# %% Create final RectifHyd dataset
rectifhyd =
  rectifhyd_prelim |>
  mutate(recommended_mwh = ifelse(recommended_data == 'rectifhyd', rectifhyd_mwh, eia_mwh)) |>
  mutate(
    eia_id = as.integer(eia_id),
    year = as.integer(year),
  ) |>
  mutate(across(where(is.double), \(x) round(x, 4)))

# %% Write output
rectifhyd |>
  write_csv(output_file)

message('Wrote final Rectifhyd file: ', output_file)

# %% Diagnostic: version comparison plots
rectifhyd_long =
  bind_rows(
    read_csv(output_file) |> mutate(version = "1.4.0"),
    read_csv(prev_version_file) |> rename_all(tolower) |> mutate(version = "1.3.0"),
    read_csv(older_version_file) |> rename_all(tolower) |> mutate(version = "1.2.1"),
    read_csv(original_version_file, comment = '##') |>
      rename_all(tolower) |>
      mutate(version = "1.0.1")
  ) |>
  mutate(recommended_data = tolower(recommended_data)) |>
  mutate(recommended_mwh = ifelse(recommended_data == 'rectifhyd', rectifhyd_mwh, eia_mwh)) |>
  mutate(date = as.POSIXct(fast_strptime(sprintf("%s-%s", year, month), "%Y-%b"))) |>
  mutate(
    data_source = case_when(
      recommended_data == 'rectifhyd' ~ s('rectifhyd_{rectifhyd_method}'),
      recommended_data == 'eia-923' ~ 'EIA-923'
    ),
    data_source_with_version = s('{data_source}_{version}')
  )


# rectifhyd_version_comparison_plot(rectifhyd_long, version_compare_plot_file, random_subsample = 20)
rectifhyd_version_comparison_plot(rectifhyd_long, version_compare_plot_file)

# %% Diagnostic: data source comparison
rectifhyd_long |>
  mutate(
    recommended_source = ifelse(
      recommended_data == 'eia-923',
      'EIA-923',
      s('rectifhyd_{rectifhyd_method}')
    )
  ) |>
  mutate(
    recommended_source = ifelse(
      recommended_source == 'rectifhyd_basin_outlet',
      'rectifhyd_outlet_basin',
      recommended_source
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
  paletteer::scale_fill_paletteer_d("awtools::mpalette", name = 'Recommended\ndata source') +
  labs(
    y = '% of total data points',
    x = 'RectifHyd Version',
    title = 'Recomended data sources in each RectifHyd Version'
  ) +
  guides(fill = guide_legend(nrow = 4))
ggsave('plots/data_source_comparison.png', width = 6, height = 6)
