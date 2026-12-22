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
#   - output/RectifHyd_v1.x.csv - final versioned dataset (CSV)
#   - output/RectifHyd_v1.x.parquet - final versioned dataset (Parquet, zstd)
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
#   v1.4.1 - CB - Dec 2026 bug fix release (2001-2024)
#               - Fix annual sum check, state comparison plot filter, add QA assertions
#   v1.5.0 - CB - Dec 2026 final release extending through 2025
# ==============================================================================

# %% Libraries
library(conflicted)
conflicted::conflicts_prefer(dplyr::filter)
library(tidyverse)
library(arrow)
library(glue)
s <- glue::glue
library(paletteer)

source('utilities.R')

options(
  readr.show_progress = FALSE,
  readr.show_col_types = FALSE,
  pillar.width = 1000
)

# %%
rf_version <- "v1.5.0"
end_year <- 2025

# %% File paths and settings
prelim_input_file <- s("output/RectifHyd_Q90_Spill_smoothed_update_{end_year}.csv")
final_output_file <- s("output/RectifHyd_{rf_version}.csv")
final_parquet_file <- s("output/RectifHyd_{rf_version}.parquet")

# Files for version comparison (adjust paths as needed)
past_versions <- c(
  "previous_versions/RectifHyd_v1.4.1.csv",
  "previous_versions/RectifHyd_v1.4.0.csv",
  "previous_versions/RectifHyd_v1.3.csv",
  "previous_versions/RectifHyd_v1.2.1.csv",
  "previous_versions/RectifHyd_v1.0.1.csv"
)
past_versions <- past_versions[file.exists(past_versions)]

version_compare_plot_file <- "plots/rectifhyd_version_comparison.pdf"

# %% Create final RectifHyd dataset
rectifhyd <-
  read_csv(prelim_input_file) |>
  mutate(recommended_mwh = ifelse(recommended_data == 'rectifhyd', rectifhyd_mwh, eia_mwh)) |>
  mutate(
    eia_id = as.integer(eia_id),
    year = as.integer(year),
  ) |>
  mutate(across(where(is.double), \(x) round(x, 4))) |>
  arrange(eia_id, date)

# %% Write output
rectifhyd |>
  write_csv(final_output_file)
rectifhyd |>
  write_parquet(final_parquet_file, compression = "zstd")

message("Wrote final RectifHyd files: ", final_output_file, " and ", final_parquet_file)

# %% Automated QA assertions on current version
n_dupes <- rectifhyd |> count(eia_id, year, month) |> filter(n > 1) |> nrow()
n_na_rec <- sum(is.na(rectifhyd$recommended_mwh))
n_neg_rf <- sum(rectifhyd$rectifhyd_mwh < 0, na.rm = TRUE)
n_neg_rec <- sum(rectifhyd$recommended_mwh < 0, na.rm = TRUE)
n_exceed_np <- rectifhyd |>
  filter(!is.na(rectifhyd_mwh), rectifhyd_mwh / n_hours > nameplate_mw * 1.051) |>
  nrow()
n_resops_post2020 <- rectifhyd |>
  filter(year > 2020, rectifhyd_method == "resops") |>
  nrow()

message(s(
  "QA summary ({rf_version}): dupes={n_dupes}, na_recommended={n_na_rec}, ",
  "neg_rf={n_neg_rf}, neg_rec={n_neg_rec}, exceed_105pct_np={n_exceed_np}, ",
  "resops_post2020={n_resops_post2020}"
))
stopifnot(
  n_dupes == 0,
  n_na_rec == 0,
  n_neg_rf == 0,
  n_neg_rec == 0,
  n_exceed_np == 0,
  n_resops_post2020 == 0
)

# %% Check data consistency
check_annual_sum <- function(rf, thresh = 10) {
  rf |>
    group_by(eia_id, year, version) |>
    summarise(
      eia = sum(eia_mwh),
      rectifhyd = sum(rectifhyd_mwh),
      n_eia_imputed = length(which(eia_monthly_imputed)),
      any_scaled = any(scaled, na.rm = TRUE),
      .groups = "drop"
    ) |>
    filter((n_eia_imputed == 0 | n_eia_imputed == 12) & !any_scaled) |>
    mutate(diff_mwh = rectifhyd - eia) |>
    mutate(pdiff = (rectifhyd - eia) / ((eia + rectifhyd) / 2)) |>
    filter(abs(diff_mwh) > thresh) |>
    print()
}
rf_versions <- bind_rows(
  read_csv(final_output_file) |>
    mutate(eia_id = as.character(eia_id)) |>
    rename_all(tolower) |>
    mutate(version = rf_version),
  map_dfr(past_versions, \(fn) {
    version_num <- fn |>
      basename() |>
      tools::file_path_sans_ext() |>
      str_split_i('_', 2)
    read_csv(fn, comment = ifelse(version_num == 'v1.0.1', '##', '#')) |>
      rename_all(tolower) |>
      mutate(eia_id = as.character(eia_id)) |>
      mutate(version = version_num)
  })
)

message('Years with large differences from EIA')
rf_versions |> check_annual_sum()

# %% Diagnostic: version comparison plots
rectifhyd_long <-
  rf_versions |>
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

message('Count of unique plants per verision:')
rectifhyd_long |> group_by(version) |> summarise(n = length(unique(eia_id))) |> print()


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
  theme(legend.position = 'bottom') +
  paletteer::scale_fill_paletteer_d("awtools::mpalette", name = 'Recommended\ndata source') +
  labs(
    y = '% of total data points',
    x = 'RectifHyd Version',
    title = 'Recommended data sources in each RectifHyd Version'
  ) +
  guides(fill = guide_legend(nrow = 4))
ggsave('plots/data_source_comparison.png', width = 6, height = 6)


# %%  Diagnostic: by state

rectifhyd_long |>
  filter(version == rf_version) |>
  pivot_longer(c(eia_mwh, rectifhyd_mwh)) |>
  group_by(state, date, name) |>
  summarise(total = sum(value, na.rm = TRUE), .groups = "drop") |>
  ggplot() +
  geom_line(aes(date, total, color = name)) +
  facet_wrap(~state, scales = 'free_y') +
  theme_minimal() +
  theme(strip.background = element_blank())
ggsave('plots/timeseries_comparison_by_state.png', width = 12, height = 12)
