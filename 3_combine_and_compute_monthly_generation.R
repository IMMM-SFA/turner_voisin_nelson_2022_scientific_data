# ==============================================================================
# Script: 3_combine_and_compute_monthly_generation.R
# Project: RectifHyd - Rectified Hydropower Generation Dataset
# ==============================================================================
#
# Purpose:
#   Combine the monthly flow fractions from scripts 2a and 2b with annual EIA
#   generation data to produce rectified monthly generation estimates. This is
#   the core disaggregation step that applies flow-based fractions to annual
#   totals while enforcing physical constraints.
#
# Inputs:
#   - Output_1_EIA_MWh.csv - EIA monthly generation data
#   - Output_2a_release_fractions.csv - release-based monthly fractions
#   - Output_2b_huc4_fractions.csv - HUC4 flow-based monthly fractions
#
# Outputs:
#   - RectifHyd_Q90_Spill_smoothed_yyyy.csv - main output
#   - combined_data_with_PNNL_calcs.csv - all intermediate calculations
#
#  Steps:
#   1. Combine release-based and HUC4-based disag fractions (release preferred)
#   2. Impute missing EIA monthly values. Ghis is only used to get an estimate
#      of the EIA based monthly fraction, flow based disag is always preferred
#   3. Do the annual to monthly disag:
#      a. Use the release based disag fractions if they are available (falling
#         back to HUC4 flow for uncovered years such as post-2020 ResOpsUS)
#      b. If monthly generation exceeds 105% of nameplate capacity, smooth the
#         flow-based fractions and rescale so annual total gen is preserved.
#   4. The output tracks which values were smoothed, scaled, and imputed
#
#
# Notes:
#   - Plants in AK and HI are excluded (limited flow data coverage)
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
#               - Speed up and improve the disag algorithm to better account for
#                 nameplate capacity and missing data
#   v1.4.1 - CB - Dec 2026 bug fixes
#               - Remove arbitrary 0.25 monthly fraction cap (enforce nameplate only)
#               - Fix scaling-overwrite bug after smoothing loop
#               - Fall back to HUC4 fractions for uncovered release years (post-2020 ResOpsUS)
#               - Validate EIA imputation cache and use coalesce() to prevent NA overwrites
#               - Add deterministic seed for missRanger()
#   v1.5.0 - CB - Dec 2026 final release extending through 2025
# ==============================================================================

# %% Libraries and options
library(conflicted)
conflicted::conflicts_prefer(dplyr::filter)
library(tidyverse)
library(viridis)
library(missRanger)

options(
  readr.show_progress = FALSE,
  readr.show_col_types = FALSE,
  pillar.width = 1000
)

# %% File paths and settings
start_year <- 2001
end_year <- 2025
seed <- 42

release_fractions_file <- "output/Output_2a_release_fractions.csv"
huc4_fractions_file <- "output/Output_2b_huc4_fractions.csv"
eia_file <- "output/Output_1_EIA_MWh.csv"
prelim_output_file <- paste0("output/RectifHyd_Q90_Spill_smoothed_update_", end_year, ".csv")
combined_data_file <- "output/combined_data_with_PNNL_calcs.csv"
netgen_file <- "output/NetGen_provisional_MWh.csv"
eia_gen_with_imputed_fn <- paste0("output/eia923_with_imputed_", start_year, "_", end_year, ".csv")

# %% Calculate hours per month for MWh to MW conversion
hours_per_month <-
  tibble(
    date = seq(ISOdate(start_year, 1, 1), to = ISOdate(end_year, 12, 31), by = "day")
  ) |>
  mutate(
    date = lubridate::date(date),
    year = lubridate::year(date),
    month = lubridate::month(date)
  ) |>
  group_by(year, month) |>
  summarise(n_days = n(), .groups = "drop") |>
  ungroup() |>
  mutate(n_hours = n_days * 24) |>
  left_join(tibble(month = 1:12, month_abb = month.abb), by = "month") |>
  mutate(month = factor(month_abb, levels = month.abb)) |>
  select(year, month, n_hours)

year_month_seq <-
  expand.grid(
    year = start_year:end_year,
    month = factor(month.abb, levels = month.abb, ordered = TRUE)
  )

# %% load previously computed disag fractions
# release-based fractions (preferred where available)
release_based_fractions <- read_csv(release_fractions_file)

# Load HUC4-based fractions (fallback)
huc4_based_fractions <- read_csv(huc4_fractions_file)

# %% Combine fraction sources
# Prefer release-based fractions for any plant-year with complete 12-month non-NA
# coverage, and fall back to HUC4-based fractions for uncovered years (including
# post-2020 ResOpsUS plants) and HUC4-only plants.
release_complete <-
  release_based_fractions |>
  filter(year %in% start_year:end_year, !is.na(eha_ptid)) |>
  group_by(eha_ptid, year) |>
  filter(n() == 12, !any(is.na(fraction))) |>
  ungroup() |>
  mutate(f_type = release_fraction_type) |>
  select(eha_ptid, year, month, fraction, f_type)

huc4_fallback <-
  huc4_based_fractions |>
  filter(year %in% start_year:end_year, !is.na(eha_ptid)) |>
  anti_join(
    release_complete |> distinct(eha_ptid, year),
    by = join_by(eha_ptid, year)
  ) |>
  mutate(f_type = "huc4") |>
  select(eha_ptid, year, month, fraction, f_type)

all_fractions <- bind_rows(release_complete, huc4_fallback)

# %% Load and impute EIA data
eia_raw <- read_csv(eia_file)

month_num <- 1:12 |> `names<-`(month.abb)

# Impute all missing monthly values
# this is only used to get an estimate of the EIA based monthly fraction
# flow based disag is preferred
use_cached_imputation <- FALSE
if (
  file.exists(eia_gen_with_imputed_fn) &&
    file.mtime(eia_gen_with_imputed_fn) >= file.mtime(eia_file)
) {
  eia_imputed_cached <- read_csv(eia_gen_with_imputed_fn)
  use_cached_imputation <-
    setequal(as.numeric(eia_imputed_cached$eia_id), as.numeric(eia_raw$eia_id)) &&
    setequal(as.integer(eia_imputed_cached$year), as.integer(eia_raw$year))
}

if (use_cached_imputation) {
  message("Using validated cached EIA imputation: ", eia_gen_with_imputed_fn)
  eia_imputed_values <- eia_imputed_cached
} else {
  set.seed(seed)
  eia_imputed_values <-
    eia_raw |>
    select(eia_id, year, nameplate_mw, all_of(month.abb)) |>
    pivot_longer(-c(eia_id, year, nameplate_mw), names_to = "month") |>
    mutate(month = month_num[month]) |>
    pivot_wider(id_cols = c(year, month), names_from = eia_id) |>
    missRanger(num.trees = 100, maxiter = 3, pmm.k = 3, seed = seed) |>
    pivot_longer(-c(year, month), names_to = "eia_id") |>
    mutate(month = month.abb[month]) |>
    pivot_wider(id_cols = c(year, eia_id), names_from = month) |>
    mutate(netgen_annual = Jan + Feb + Mar + Apr + May + Jun + Jul + Aug + Sep + Oct + Nov + Dec)

  write_csv(eia_imputed_values, eia_gen_with_imputed_fn)
}


eia_raw_with_imputed <-
  eia_raw |>
  pivot_longer(
    cols = -c(eia_id, year, freq, plant, eha_ptid, state, nameplate_mw, netgen_annual),
    names_to = "month",
    values_to = "eia_mwh"
  ) |>
  left_join(
    eia_imputed_values |>
      rename(netgen_annual_computed = netgen_annual) |>
      mutate(eia_id = as.numeric(eia_id)) |>
      pivot_longer(
        cols = -c(eia_id, year, netgen_annual_computed),
        names_to = "month",
        values_to = "eia_mwh_imputed"
      ),
    by = join_by(eia_id, year, month)
  ) |>
  mutate(eia_monthly_imputed = ifelse(is.na(eia_mwh), TRUE, FALSE)) |>
  mutate(eia_mwh = coalesce(eia_mwh, eia_mwh_imputed)) |>
  mutate(eia_mwh = if_else(eia_mwh < 0, 0, eia_mwh)) |>
  group_by(eia_id, year) |>
  mutate(
    netgen_annual = ifelse(
      # replace the annual gen if it was missing or all 12 months were imputed
      any(is.na(netgen_annual)) | length(which(eia_monthly_imputed)) == 12,
      sum(eia_mwh),
      netgen_annual
    )
  ) |>
  select(-eia_mwh_imputed, -netgen_annual_computed) |>
  ungroup()

# %% Verify annual totals are consistent after imputation
# This check compares raw vs imputed annual totals; the rectifhyd comparison
# requires the final output from script 4 (run separately if needed)
ann_check <-
  eia_raw_with_imputed |>
  group_by(eia_id, year) |>
  summarise(
    n_imputed = length(which(eia_monthly_imputed)),
    eia_ann_from_mon_raw = sum(eia_mwh, na.rm = T),
    eia_raw_ann = netgen_annual[1],
    .groups = 'drop'
  )

# should return zero rows
ann_check |> filter((eia_ann_from_mon_raw - eia_raw_ann) > 1 & n_imputed == 0)


# %% Prepare EIA data for disaggregation
eia_data <-
  eia_raw_with_imputed |>
  arrange(year, month) |>
  left_join(hours_per_month, c("year", "month")) |>
  group_by(eia_id, year) |>
  mutate(eia_fraction = eia_mwh / sum(eia_mwh)) |>
  ungroup()

# %% Perform disaggregation with smoothing
combined_data_with_pnnl_calcs <-
  eia_data |>
  left_join(all_fractions, by = c("year", "month", "eha_ptid" = "eha_ptid")) |>
  mutate(fraction = if_else(is.na(fraction), eia_fraction, fraction)) |>
  replace_na(list(fraction = 0, freq = "not noted", eia_mwh = 0)) |>
  group_by(eha_ptid, year) |>
  mutate(
    fraction = if_else(fraction == 0, 0.005, fraction),
    fraction = fraction / sum(fraction)
  ) |>
  ungroup() |>
  filter(!is.na(eia_mwh), !is.na(nameplate_mw)) |>
  mutate(month = factor(month, levels = month.abb)) |>
  arrange(eia_id, year, month) |>
  mutate(
    pnnl_mwh = netgen_annual * fraction,
    pnnl_mw = pnnl_mwh / n_hours,
    eia_mw = eia_mwh / n_hours,
    max_mwh = nameplate_mw * n_hours,
    max_frac = if_else(netgen_annual > 0, max_mwh / netgen_annual, Inf)
  ) |>
  filter(!state %in% c("AK", "HI")) |>
  group_by(year) |>
  group_split() |>
  map_dfr(function(x) {
    message(x$year[1])
    x |>
      group_by(eia_id) |>
      group_split() |>
      map_dfr(
        function(x_yr) {
          smoothed <- FALSE
          scaled <- FALSE
          counter <- 0
          max_iter <- 50

          # Apply loess smoothing (span = 0.2) only when monthly generation exceeds
          # 105% of nameplate capacity (5% buffer for data error). The legacy 0.25
          # monthly fraction cap was removed in v1.4.1 to preserve strongly seasonal
          # hydrologic profiles. If smoothing does not converge within max_iter
          # (e.g. annual generation exceeds nameplate capacity), scale monthly
          # generation down so the peak month equals nameplate capacity.
          repeat {
            np_test <- any(
              x_yr[["pnnl_mw"]] > x_yr[["nameplate_mw"]] * 1.05,
              na.rm = TRUE
            )

            if (nrow(x_yr) < 12 || is.na(np_test)) {
              warning(
                "Unexpected data for: ",
                unique(x_yr$eia_id),
                " ",
                unique(x_yr$year),
                " -- skipping smoothing"
              )
              return(x_yr |> mutate(smoothed = FALSE, scaled = FALSE))
            }

            if (!np_test) {
              break
            }

            if (counter >= max_iter) {
              warning(
                "Smoothing failed, scaling used for: ",
                unique(x_yr$eia_id),
                " ",
                unique(x_yr$year)
              )
              max_mw <- max(x_yr[["pnnl_mw"]], na.rm = TRUE)
              if (is.finite(max_mw) && max_mw > 0) {
                x_yr <-
                  x_yr |>
                  mutate(
                    pnnl_mw = pnnl_mw / max_mw * nameplate_mw,
                    pnnl_mwh = pnnl_mw * n_hours
                  )
              }
              scaled <- TRUE
              break
            }

            smoothed <- TRUE
            counter <- counter + 1

            # Pad year on both ends for cyclic loess smoothing, capping each month
            # at its own nameplate-based max_frac
            x_yr <-
              bind_rows(x_yr, x_yr, x_yr) |>
              mutate(
                fraction = if_else(
                  fraction > max_frac,
                  max_frac,
                  fraction
                )
              ) %>%
              mutate(
                mth = 1:36,
                fraction_smoothed = predict(loess(
                  fraction ~ mth,
                  span = 0.2,
                  data = .
                ))
              ) %>%
              .[13:24, ] |>
              mutate(
                fraction_smoothed = if_else(fraction_smoothed < 0, 0, fraction_smoothed)
              ) |>
              mutate(
                fraction = if (sum(fraction_smoothed) > 0) {
                  fraction_smoothed / sum(fraction_smoothed)
                } else {
                  rep(1 / n(), n())
                }
              ) |>
              select(-mth, -fraction_smoothed) |>
              mutate(
                pnnl_mwh = fraction * netgen_annual,
                pnnl_mw = pnnl_mwh / n_hours
              )
          }

          return(x_yr |> mutate(smoothed = !!smoothed, scaled = !!scaled))
        },
        .progress = TRUE
      )
  })

# %% Identify plants that should use EIA data
recommended_eia_switch <-
  combined_data_with_pnnl_calcs |>
  filter(freq == "M") |>
  distinct(year, eia_id) |>
  mutate(use_eia_monthly = TRUE)


# %% Create final rectifhyd dataset
# Preserve pnnl_mwh from the smoothing/scaling loop (do NOT recompute from
# netgen_annual * fraction, which would overwrite scaled values).
rectifhyd_prelim <-
  combined_data_with_pnnl_calcs |>
  ungroup() |>
  mutate(eia_monthly_imputed = ifelse(is.na(eia_monthly_imputed), FALSE, eia_monthly_imputed)) |>
  select(
    eia_id,
    eha_ptid,
    plant,
    state,
    year,
    month,
    nameplate_mw,
    eia_fraction,
    eia_mwh,
    eia_obs_freq = freq,
    rectifhyd_fraction = fraction,
    rectifhyd_mwh = pnnl_mwh,
    rectifhyd_method = f_type,
    smoothed,
    scaled,
    eia_monthly_imputed
  ) |>
  arrange(eha_ptid, year, month) |>
  # Mark plants without flow proxy data as NO FLOW DATA (recommended_data falls back to EIA-923)
  replace_na(list(rectifhyd_method = "NO FLOW DATA")) |>
  mutate(
    rectifhyd_mwh = if_else(rectifhyd_method == "NO FLOW DATA", NA_real_, rectifhyd_mwh),
    rectifhyd_fraction = if_else(
      rectifhyd_method == "NO FLOW DATA",
      NA_real_,
      rectifhyd_fraction
    )
  ) |>
  left_join(recommended_eia_switch, by = join_by(eia_id, year)) |>
  mutate(
    use_eia_monthly = ifelse(is.na(use_eia_monthly), FALSE, use_eia_monthly)
  ) |>
  mutate(
    recommended_data = case_when(
      use_eia_monthly ~ "EIA-923",
      rectifhyd_method == "NO FLOW DATA" ~ "EIA-923",
      is.na(rectifhyd_method) ~ "EIA-923",
      .default = "rectifhyd"
    )
  ) |>
  mutate(
    eia_id = as.character(eia_id),
    year = as.integer(year)
  ) |>
  mutate(across(where(is.double), \(x) round(x, 4))) |>
  mutate(
    date = ym(sprintf('%s-%s', year, month)),
    monthi = month(date),
    n_hours = days_in_month(date) * 24
  )


# %% Print summary and write output
rectifhyd_prelim |>
  count(year) |>
  print(n = 30)

rectifhyd_prelim |>
  write_csv(prelim_output_file)

write_csv(combined_data_with_pnnl_calcs, combined_data_file)

# %% Diagnostic plots (compare fractions by region)
read_csv(prelim_output_file) |>
  filter(
    year == 2020,
    eia_obs_freq != "M"
  ) |>
  mutate(
    state = case_when(
      eia_id == 297 ~ "CA",
      TRUE ~ state
    )
  ) |>
  filter(
    !eia_id %in% c(57690, 61217),
    !state %in% c("AK", "HI")
  ) |>
  mutate(month = factor(month, levels = month.abb)) |>
  select(eia_id, state, month, `EIA-923` = eia_fraction, rectifhyd = rectifhyd_fraction) |>
  arrange(eia_id, month) |>
  left_join(tibble(state = state.abb, division = state.division), by = "state") |>
  # mutate(division = gsub(" ", "\n", division)) |>
  ggplot(aes(month, rectifhyd, group = eia_id)) +
  geom_line(col = "grey", alpha = 0.5) +
  geom_line(aes(y = `EIA-923`), col = "black", lwd = 0.8, linetype = 2) +
  facet_wrap(~division, nrow = 3) +
  theme_classic() +
  scale_x_discrete(breaks = c("Jan", "Apr", "Jul", "Oct")) +
  theme(
    strip.background = element_blank(),
    axis.text.y = element_text(size = 12),
    plot.title = element_text(size = 14, face = "bold"),
    strip.placement = "inside",
    strip.text = element_text(size = 12, vjust = 0)
  ) +
  labs(
    y = NULL,
    title = "RectifHyd generation allocation compared to EIA-923",
    subtitle = 'black=EIA, grey=RectifHyd',
    x = NULL
  )
ggsave('plots/monthly_disag_allocation_923_compare.pdf', width = 14, height = 8)

# %% Diagnostic: capacity factor heatmap

read_csv(prelim_output_file) |>
  group_by(eia_id, year) |>
  filter(eia_obs_freq != "M") |>
  mutate(pnnl_mwh = sum(rectifhyd_mwh)) |>
  ungroup() |>
  mutate(pnnl_mwh = rectifhyd_mwh) |>
  mutate(
    rec_mwh = ifelse(recommended_data == 'EIA-923', eia_mwh, rectifhyd_mwh)
  ) |>
  mutate(month = factor(month, levels = month.abb)) |>
  arrange(eia_id, year, month) |>
  filter(!(is.na(eia_mwh) & is.na(pnnl_mwh))) |>
  filter(!is.na(pnnl_mwh)) |>
  group_by(state, year, month) |>
  mutate(cap_mwh = nameplate_mw * n_hours) |>
  summarise(
    rectifhyd = sum(pnnl_mwh),
    eia = sum(eia_mwh),
    recommended = sum(rec_mwh),
    cap_mwh = sum(cap_mwh),
    .groups = "drop"
  ) |>
  gather(data, mwh, -state, -year, -month, -cap_mwh) |>
  mutate(cap_factor = mwh / cap_mwh) |>
  filter(state %in% c("VT", "ID", "WY", "CA", 'OR', "WA")) |>
  ggplot(aes(year, month, fill = cap_factor)) +
  geom_tile() +
  facet_grid(state ~ data) +
  scale_fill_viridis() +
  theme_minimal() +
  labs(y = '')
ggsave('plots/data_source_heatmap_by_state.pdf', width = 12, height = 10)
