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
#   - RectifHyd_Q90_Spill_smoothed_SMOOTH_update_2024.csv - main output
#   - combined_data_with_PNNL_calcs.csv - intermediate calculations
#   - NetGen_provisional_MWh.csv - provisional monthly generation
#
# Key Processing Steps:
#   1. Combine release-based and HUC4-based fractions (release preferred)
#   2. Impute missing EIA monthly values using missRanger
#   3. Multiply annual generation by monthly fractions
#   4. Apply smoothing loop to enforce constraints:
#      - No month > 25% of annual generation
#      - No month exceeding nameplate capacity
#   5. Flag plants where EIA monthly data should be used directly
#   6. Mark smoothed, scaled, and imputed values
#
# Smoothing Algorithm:
#   The loess smoothing loop (span=0.3) iteratively smooths monthly fractions
#   until constraints are satisfied or 50 iterations reached. This prevents
#   unrealistic spiky profiles while preserving seasonal patterns.
#   [TODO: Explain why 25% threshold was chosen]
#   [TODO: Document cases where scaling is applied instead of smoothing]
#
# Recommended Data Flag:
#   Plants with "M" (monthly) reporting frequency in recent years keep their
#   EIA values since they represent actual observations rather than imputation.
#   [TODO: Explain the 2020-2024 cutoff for this flag]
#
# Notes:
#   - Plants in AK and HI are excluded (limited flow data coverage)
#   - [TODO: Document edge cases and manual overrides]
#
# Authors: Sean Turner (sean.turner@pnnl.gov)
#          Cameron Bracken (cameron.bracken@pnnl.gov)
#
# Version History:
#   v1.0.0 - ST - Original version
#   v1.2.1 - CB - Oct 2023 update
#   v1.3.0 - CB - May 2024 update
#   v1.4.0 - CB - Jan 2026 update extending through 2024
# ==============================================================================

# %% Libraries and options
library(tidyverse)
library(viridis)
library(missRanger)

options(
  readr.show_progress = FALSE,
  readr.show_col_types = FALSE,
  pillar.width = 1e6
)

# %% File paths and settings
start_year = 2001
end_year = 2024

release_fractions_file = "output/Output_2a_release_fractions.csv"
huc4_fractions_file = "output/Output_2b_huc4_fractions.csv"
eia_file = "output/Output_1_EIA_MWh.csv"
output_file = "output/RectifHyd_Q90_Spill_smoothed_update_2024.csv"
combined_data_file = "output/combined_data_with_PNNL_calcs.csv"
netgen_file = "output/NetGen_provisional_MWh.csv"

# %% Calculate hours per month for MWh to MW conversion
hours_per_month =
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

year_month_seq =
  expand.grid(
    year = start_year:end_year,
    month = factor(month.abb, levels = month.abb, ordered = TRUE)
  )

# %% Load release-based fractions (preferred where available)
release_based_fractions =
  read_csv(
    release_fractions_file,
    col_types = c(
      "eha_ptid" = "c",
      "year" = "i",
      "month" = "c",
      "fraction" = "d"
    )
  )

# %% Load HUC4-based fractions (fallback)
huc4_based_fractions =
  read_csv(
    huc4_fractions_file,
    col_types = c(
      "eha_ptid" = "c",
      "year" = "i",
      "month" = "c",
      "fraction" = "d"
    )
  )

# %% Combine fraction sources
# Fill out missing years in release based fractions using huc_4 based fractions
# CB May 2023 We used imputation to fill in this data so this code is obsolete
# leaving it in as a check, no ids should be printed out
release_huc4_mix =
  release_based_fractions |>
  split(f = ~eha_ptid) |>
  map_dfr(function(plant) {
    plant |>
      split(f = ~year) |>
      map_dfr(function(yr) {
        if (!any(is.na(yr[["fraction"]]))) {
          return(yr |> mutate(f_type = "release"))
        }
        message(yr$eha_ptid[1])

        huc4_based_fractions |>
          filter(
            year == unique(yr[["year"]]),
            eha_ptid == unique(yr[["eha_ptid"]])
          ) |>
          left_join(yr |> select(-fraction), by = c("eha_ptid", "year", "month")) |>
          mutate(f_type = "huc4")
      })
  })

all_fractions =
  huc4_based_fractions |>
  filter(!(eha_ptid %in% release_huc4_mix[["eha_ptid"]])) |>
  mutate(f_type = "huc4") |>
  bind_rows(release_huc4_mix)

# %% Load and impute EIA data
# TODO finish updating the naming to use lower case variables
eia_raw = read_csv(eia_file) |> rename(EIA_ID = eia_id)

eia_missing =
  eia_raw |>
  pivot_longer(-c(EIA_ID, EHA_PtID, year, plant, state, nameplate_MW, freq, netgen_annual)) |>
  filter(is.na(value)) |>
  select(EIA_ID, EHA_PtID, year, month = name) |>
  mutate(eia_imputed = TRUE)

month_num = 1:12 |> `names<-`(month.abb)

# Impute all missing monthly values
# this is only used to get an estimate of the EIA based monthly fraction
# flow based disag is preferred
eia_imputed_values =
  eia_raw |>
  select(EIA_ID, year, nameplate_MW, all_of(month.abb)) |>
  pivot_longer(-c(EIA_ID, year, nameplate_MW), names_to = "month") |>
  mutate(month = month_num[month]) |>
  pivot_wider(id_cols = c(year, month), names_from = EIA_ID) |>
  missRanger() |>
  pivot_longer(-c(year, month), names_to = "EIA_ID") |>
  mutate(month = month.abb[month]) |>
  pivot_wider(id_cols = c(year, EIA_ID), names_from = month) |>
  mutate(netgen_annual = Jan + Feb + Mar + Apr + May + Jun + Jul + Aug + Sep + Oct + Nov + Dec)

eia_imputed =
  eia_raw |>
  select(-all_of(month.abb), -netgen_annual) |>
  inner_join(eia_imputed_values |> mutate(eia_id = as.numeric(EIA_ID)), by = join_by(EIA_ID, year))

# %% Prepare EIA data for disaggregation
EIA_data =
  eia_imputed |>
  pivot_longer(
    cols = -c(eia_id, year, freq, plant, EHA_PtID, state, nameplate_MW, netgen_annual),
    names_to = "month",
    values_to = "EIA_MWh"
  ) |>
  arrange(year, month) |>
  left_join(hours_per_month, c("year", "month")) |>
  group_by(eia_id, year) |>
  mutate(EIA_fraction = EIA_MWh / sum(EIA_MWh)) |>
  ungroup()

# %% Perform disaggregation with smoothing
combined_data_with_PNNL_calcs =
  EIA_data |>
  left_join(all_fractions, by = c("year", "month", "EHA_PtID" = "eha_ptid")) |>
  mutate(fraction = if_else(is.na(fraction), EIA_fraction, fraction)) |>
  replace_na(list(fraction = 0, freq = "not noted", EIA_MWh = 0)) |>
  group_by(EHA_PtID, year) |>
  mutate(
    fraction = if_else(fraction == 0, 0.005, fraction),
    fraction = fraction / sum(fraction)
  ) |>
  ungroup() |>
  filter(!is.na(EIA_MWh), !is.na(nameplate_MW)) |>
  mutate(month = factor(month, levels = month.abb)) |>
  arrange(eia_id, year, month) |>
  mutate(
    PNNL_MWh = netgen_annual * fraction,
    PNNL_MW = PNNL_MWh / n_hours,
    EIA_MW = EIA_MWh / n_hours
  ) |>
  group_by(eia_id) |>
  filter(!state %in% c("AK", "HI")) |>
  group_split() |>
  map_dfr(function(x) {
    message(x$year, 1)
    x |>
      group_by(year) |>
      group_split() |>
      map_dfr(
        function(x_yr) {
          smoothed = FALSE
          scaled = FALSE
          counter = 0

          # message(unique(x$eia_id), " ", unique(x_yr$year))
          # We apply a loess smoothing spline to the provisional allocation factors
          # (low degree of smoothing; span = 0.2), repeating until generation is more
          # reasonable with nameplate capacity not exceeded and no monthly factor
          # greater than 0.25, which would imply a quarter of annual generation
          # occurring in a single month. This threshold was selected based on an
          # analysis of existing monthly generating data across observed plants
          # (0.25 is very rarely exceeded). Final adjusted factors are then multiplied
          # by observed annual generation to create a rectified set of monthly generation
          # estimates that sum to observed annual generation at each plant.
          repeat {
            max_fraction = max(x_yr[["fraction"]])
            np_test = any(x_yr[["PNNL_MW"]] > (x_yr[["nameplate_MW"]]))

            counter = counter + 1

            if (max_fraction > 0.25 | np_test == TRUE) {
              smoothed = TRUE

              if (nrow(x_yr) < 12) {
                browser()
              }

              # Stick together the same year on the back and the front for smoothing
              x_yr =
                bind_rows(x_yr, x_yr, x_yr) |>
                mutate(
                  mth = 1:36,
                  fraction_smoothed = predict(loess(
                    fraction ~ mth,
                    span = 0.2,
                    data = pick(everything())
                  ))
                ) |>
                slice(13:24) |>
                mutate(fraction_smoothed = if_else(fraction_smoothed < 0, 0, fraction_smoothed)) |>
                mutate(fraction = fraction_smoothed / sum(fraction_smoothed)) |>
                select(-mth, -fraction_smoothed) |>
                mutate(PNNL_MWh = fraction * netgen_annual, PNNL_MW = PNNL_MWh / n_hours)
            }

            if (counter >= 50) {
              # Bail out if the smoothing is taking too long
              message("Scaling monthly distribution")
              x_yr =
                x_yr |>
                mutate(fraction = 1 / 12) |>
                # Instead of assigning a flat profile, shift the monthly distribution down so the max
                # is the nameplate capacity, preserving the monthly shape (this happens only rarely)
                mutate(
                  PNNL_MW = fraction * netgen_annual / n_hours,
                  PNNL_MWh = PNNL_MW / max(PNNL_MW) * nameplate_MW * n_hours,
                  PNNL_MW = PNNL_MWh / n_hours
                )
              scaled = TRUE
            }

            if (
              (!max(x_yr[["fraction"]]) > 0.25 &
                !any(x_yr[["PNNL_MW"]] > (x_yr[["nameplate_MW"]]))) |
                counter >= 50
            ) {
              break
            }
          }

          return(x_yr |> mutate(smoothed = !!smoothed, scaled = !!scaled))
        },
        .progress = T
      )
  })

# %% Identify plants that should use EIA data
recommended_EIA_switch =
  combined_data_with_PNNL_calcs |>
  filter(freq == "M") |>
  distinct(year, EIA_ID = eia_id) |>
  mutate(use_eia_monthly = TRUE)


# %% Create final rectifhyd dataset
rectifhyd =
  combined_data_with_PNNL_calcs |>
  ungroup() |>
  mutate(
    PNNL_MWh = netgen_annual * fraction,
    PNNL_MW = PNNL_MWh / n_hours
  ) |>
  left_join(eia_missing, by = join_by(eia_id, EHA_PtID, year, month)) |>
  mutate(imputed = ifelse(is.na(imputed), FALSE, imputed)) |>
  select(
    EIA_ID = eia_id,
    EHA_PtID,
    plant,
    state,
    year,
    month,
    nameplate_MW,
    EIA_fraction,
    EIA_MWh,
    EIA_obs_freq = freq,
    rectifhyd_fraction = fraction,
    rectifhyd_MWh = PNNL_MWh,
    rectifhyd_method = f_type,
    smoothed,
    scaled,
    imputed
  ) |>
  arrange(EHA_PtID, year, month) |>
  replace_na(list(rectifhyd_method = "NO FLOW DATA")) |>
  mutate(
    rectifhyd_MWh = if_else(rectifhyd_method == "NO FLOW DATA", NA_real_, rectifhyd_MWh),
    rectifhyd_fraction = if_else(
      rectifhyd_method == "NO FLOW DATA",
      NA_real_,
      rectifhyd_fraction
    )
  ) |>
  left_join(recommended_EIA_switch, by = join_by(EIA_ID, year)) |>
  mutate(
    use_eia_monthly = ifelse(is.na(use_eia_monthly), FALSE, use_eia_monthly)
  ) |>
  mutate(
    recommended_data = if_else(
      use_eia_monthly | rectifhyd_method == "NO FLOW DATA",
      "EIA-923",
      "rectifhyd"
    )
  ) |>
  mutate(
    EIA_ID = as.character(EIA_ID),
    year = as.integer(year)
  ) |>
  mutate(across(where(is.double), \(x) round(x, 4))) |>
  mutate(
    date = ym(sprintf('%s-%s', year, month)),
    monthi = month(date),
    n_hours = days_in_month(date) * 24
  )


# %% Print summary and write output
rectifhyd |>
  count(year) |>
  print(n = 30)

rectifhyd |>
  write_csv(output_file)

write_csv(combined_data_with_PNNL_calcs, combined_data_file)

# %% Create filled dataset for NetGen output
combined_data_filled =
  combined_data_with_PNNL_calcs |>
  mutate(gen_MWh = if_else(freq == "M", EIA_MWh, PNNL_MWh)) |>
  mutate(gen_MWh = round(gen_MWh, 3)) |>
  mutate(month = factor(month, levels = month.abb, ordered = TRUE)) |>
  arrange(eia_id, year, month) |>
  select(EIA_ID = eia_id, year, month, gen_MWh) |>
  mutate(EIA_ID = as.integer(EIA_ID), year = as.integer(year)) |>
  group_by(EIA_ID, year, month) |>
  summarise(gen_MWh = sum(gen_MWh, na.rm = TRUE), .groups = "drop") |>
  split(f = ~EIA_ID) |>
  map_dfr(function(x) {
    x |>
      right_join(
        year_month_seq |> mutate(EIA_ID = x[["EIA_ID"]] |> unique()),
        by = c("year", "month", "EIA_ID")
      )
  })

combined_data_filled |>
  pivot_wider(names_from = month, values_from = gen_MWh) |>
  write_csv(netgen_file)

# %% Diagnostic plots (compare fractions by region)
read_csv(output_file) |>
  filter(
    year == 2020,
    EIA_obs_freq != "M"
  ) |>
  mutate(
    state = case_when(
      EIA_ID == 297 ~ "CA",
      TRUE ~ state
    )
  ) |>
  filter(
    !EIA_ID %in% c(57690, 61217),
    !state %in% c("AK", "HI")
  ) |>
  mutate(month = factor(month, levels = month.abb)) |>
  select(EIA_ID, state, month, `EIA-923` = EIA_fraction, rectifhyd = rectifhyd_fraction) |>
  arrange(EIA_ID, month) |>
  left_join(tibble(state = state.abb, division = state.division), by = "state") |>
  mutate(division = gsub(" ", "\n", division)) |>
  ggplot(aes(month, rectifhyd, group = EIA_ID)) +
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

read_csv(output_file) %>%
  rename_all(tolower) |>
  # filter(PNNL_MWh > NP_MWh)
  group_by(eia_id, year) %>%
  filter(eia_obs_freq != "M") %>%
  mutate(pnnl_mwh = sum(rectifhyd_mwh)) %>%
  ungroup() %>%
  # mutate(fraction_fixed = pnnl_mwh / mean(netgen_annual)) %>%
  # mutate(fraction_fixed_ = pnnl_mwh / sum(pnnl_mwh)) %>%
  # filter(abs(fraction_fixed - fraction_fixed_) > 0.001)
  # mutate(gen_MWh = if_else(freq == "M", EIA_MWh, pnnl_mwh)) %>%
  # mutate(gen_MWh = round(gen_MWh, 3))

  mutate(pnnl_mwh = rectifhyd_mwh) %>%
  mutate(
    rec_mwh = ifelse(recommended_data == 'EIA-923', eia_mwh, rectifhyd_mwh)
  ) |>
  mutate(month = factor(month, levels = month.abb)) %>%
  arrange(eia_id, year, month) %>%
  filter(!(is.na(eia_mwh) & is.na(pnnl_mwh))) %>%
  filter(!is.na(pnnl_mwh)) %>%
  group_by(state, year, month) %>%
  mutate(cap_mwh = nameplate_mw * n_hours) %>%
  # filter(cap_MWh <pnnl_mwh)
  summarise(
    rectifhyd = sum(pnnl_mwh),
    EIA = sum(eia_mwh),
    recommended = sum(rec_mwh),
    cap_mwh = sum(cap_mwh)
  ) %>%
  gather(data, mwh, -state, -year, -month, -cap_mwh) %>%
  mutate(cap_factor = mwh / cap_mwh) %>%
  filter(state %in% c("VT", "ID", "WY", "CA", 'OR', "WA")) %>%
  ggplot(aes(year, month, fill = cap_factor)) +
  geom_tile() +
  facet_grid(state ~ data) +
  scale_fill_viridis() +
  theme_minimal() +
  labs(y = '')
ggsave('plots/data_source_heatmap_by_state.pdf', width = 12, height = 10)
