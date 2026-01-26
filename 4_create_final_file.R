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
#   - RectifHydv1.0_Q90_Spill_smoothed_SMOOTH_update_2024.csv (from script 3)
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
#   v1.0   - Original version
#   v1.2.1 - Oct 2023 update
#   v1.3.0 - May 2024 update
#   v1.4.0 - Jan 2026 update with 2024 data
# ==============================================================================

# %% Libraries
library(tidyverse)

# %% File paths and settings
input_file = "RectifHydv1.0_Q90_Spill_smoothed_SMOOTH_update_2024.csv"
output_file = "RectifHyd_v1.4.csv"
diag_plot_file = "rectifhyd_diag.pdf"

# Files for version comparison (adjust paths as needed)
prev_version_file = "RectifHyd_v1.3.csv"
older_version_file = "~/projects/energy-exemplar/reproduceB1/RectifHyd_v1.2.1.csv"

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
    EIA_ID, plant, state, year, month, EIA_obs_freq,
    RectifHyd_method, EIA_fraction, EIA_MWh,
    RectifHyd_fraction, RectifHyd_MWh,
    recommended_data, smoothed, scaled, imputed
  ) |>
  mutate(recommended_data = if_else(recommended_data == "hydro923plus",
    "RectifHyd", recommended_data
  )) |>
  mutate(
    EIA_ID = as.integer(EIA_ID),
    year = as.integer(year)
  ) |>
  mutate(across(where(is.double), \(x) round(x, 4)))

# %% Write output
rectifhyd |>
  write_csv(output_file)

# %% Diagnostic: version comparison plots
rectifhyd_long =
  bind_rows(
    read_csv(prev_version_file) |> mutate(version = "1.3.0"),
    read_csv(older_version_file) |> mutate(version = "1.2.1")
  )

pdf(diag_plot_file, width = 10, height = 10)
rectifhyd_long |>
  group_by(EIA_ID) |>
  group_split() |>
  map(function(plant) {
    p =
      plant |>
      mutate(date = as.POSIXct(fast_strptime(sprintf("%s-%s", 2000, month), "%Y-%b"))) |>
      ggplot() +
      geom_line(aes(date, RectifHyd_MWh, linetype = version, color = version)) +
      scale_color_manual(values = c("darkblue", "darkorange")) +
      theme_bw() +
      theme(panel.grid.minor = element_blank()) +
      facet_wrap(~year) +
      scale_x_datetime(date_labels = "%b") +
      labs(title = sprintf("%s - %s", plant$EIA_ID[1], plant$plant[1]))
    print(p)
  }, .progress = TRUE)
dev.off()
