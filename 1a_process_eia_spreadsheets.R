# ==============================================================================
# Script: 1a_process_eia_spreadsheets.R
# Project: RectifHyd - Rectified Hydropower Generation Dataset
# ==============================================================================
#
# Purpose:
#   Extract and process monthly hydropower net generation data from EIA-923
#   (and historical EIA-906/920) spreadsheets. This script filters for
#   hydropower plants tracked in ORNL's Existing Hydropower Assets (EHA)
#   database and handles the varying file formats across years (2001-present).
#
# Inputs:
#   - EIA-923 spreadsheets (Data/EIA-923/) - annual generation data by plant
#   - ORNL EHA database (Data/ORNL_EHAHydro_Plant_*) - plant reference data
#
# Outputs:
#   - Output_1_EIA_MWh.csv - monthly generation for all EHA plants
#
# Key Processing Steps:
#   1. Load EHA plant IDs to define the universe of plants
#   2. Loop through each year's EIA spreadsheet (format varies by year)
#   3. Extract monthly net generation and reporting frequency
#   4. Filter for hydropower (prime mover = HY) and EHA plants
#   5. Apply quality filters (exclude plants with sparse data, cap at nameplate)
#   6. Output wide-format CSV with monthly columns
#
# Notes:
#   - EIA reporting frequency: "M" = monthly reporter, "A" = annual reporter
#   - Annual reporters have imputed monthly values in EIA data (statistical method)
#   - [TODO: Add notes about specific year format quirks]
#   - [TODO: Document any manual corrections applied]
#
# Authors: Sean Turner (sean.turner@pnnl.gov)
#          Cameron Bracken (cameron.bracken@pnnl.gov)
#
# Version History:
#   v1.0   - Original version (Sean Turner)
#   v1.2.1 - Oct 2023 update with EIA data through 2022
#   v1.3.0 - May 2024 update (2023 EIA data incomplete, not used)
#   v1.4.0 - Jan 2026 update with EIA data through 2024
#
# Data Sources:
#   - EIA-923: https://www.eia.gov/electricity/data/eia923/
#   - ORNL EHA: https://hydrosource.ornl.gov/
# ==============================================================================

# %% Libraries and options
library(readxl)
library(tidyverse)
import::from(janitor, clean_names)

options(
  readr.show_progress = FALSE,
  readr.show_col_types = FALSE,
  pillar.width = 1000
)

# %% File paths and settings
eha_version = "2023"
eia_years = 2001:2024

eha_files = list(
  `2021` = "Data/ORNL_EHAHydro_Plant_FY2021/ORNL_EHAHydroPlant_FY2021_revised.xlsx",
  `2022` = "Data/ORNL_EHAHydro_Plant_FY2022/ORNL_EHAHydro_Plant_FY2022.xlsx",
  `2023` = "Data/ORNL_EHAHydro_Plant_FY2023_rev/ORNL_EHAHydroPlant_FY2023_rev.xlsx",
  `2024` = "Data/ORNL_EHAHydroPlant_PublicFY2024.xlsx"
)

eia_file_patterns = list(
  `2001` = "Data/EIA-923/f906920_2001/f906920_2001.xls",
  `2002` = "Data/EIA-923/f906920_2002/f906920_2002.xls",
  `2003` = "Data/EIA-923/f906920_2003/f906920_2003.xls",
  `2004` = "Data/EIA-923/f906920_2004/f906920_2004.xls",
  `2005` = "Data/EIA-923/f906920_2005/f906920_2005.xls",
  `2006` = "Data/EIA-923/f906920_2006/f906920_2006.xls",
  `2007` = "Data/EIA-923/f906920_2007/f906920_2007.xls",
  `2008` = "Data/EIA-923/f923_2008/EIA923 SCHEDULES 2008.xls",
  `2009` = "Data/EIA-923/f923_2009/EIA923 SCHEDULES 2009.xls",
  `2010` = "Data/EIA-923/f923_2010/EIA923 SCHEDULES 2010.xls",
  `2011` = "Data/EIA-923/f923_2011/EIA923 SCHEDULES 2011.xlsx",
  `2012` = "Data/EIA-923/f923_2012/EIA923 SCHEDULES 2012.xlsx",
  `2013` = "Data/EIA-923/f923_2013/EIA923 SCHEDULES 2013.xlsx",
  `2014` = "Data/EIA-923/f923_2014/EIA923 SCHEDULES 2014.xlsx",
  `2015` = "Data/EIA-923/f923_2015/EIA923 SCHEDULES 2015.xlsx",
  `2016` = "Data/EIA-923/f923_2016/EIA923 SCHEDULES 2016.xlsx",
  `2017` = "Data/EIA-923/f923_2017/EIA923 SCHEDULES 2017.xlsx",
  `2018` = "Data/EIA-923/f923_2018/EIA923 SCHEDULES 2018.xlsx",
  `2019` = "Data/EIA-923/f923_2019/EIA923 SCHEDULES 2019.xlsx",
  `2020` = "Data/EIA-923/f923_2020/EIA923 SCHEDULES 2020.xlsx",
  `2021` = "Data/EIA-923/f923_2021/EIA923_Schedules_2_3_4_5_M_12_2021_Final_Revision.xlsx",
  `2022` = "Data/EIA-923/f923_2022/EIA923_Schedules_2_3_4_5_M_12_2022_Final.xlsx",
  `2023` = "Data/EIA-923/f923_2023/EIA923_Schedules_2_3_4_5_M_12_2023_Final_Revision.xlsx",
  `2024` = "Data/EIA-923/f923_2024/EIA923_Schedules_2_3_4_5_M_12_2024_Final.xlsx"
)

output_file = "Output_1_EIA_MWh.csv"

# %% Load HydroSource EHA data
hydrosource_EIA =
  read_xlsx(eha_files[[eha_version]], sheet = "Operational") |>
  select(EHA_PtID, plant = PtName, eia_id = EIA_PtID, State, CH_MW) |>
  mutate(eia_id = as.integer(eia_id)) |>
  filter(!is.na(eia_id)) |>
  filter(!eia_id %in% (pick(everything()) |> filter(duplicated(eia_id)) |> pull(eia_id)))

EIA_IDs_desired =
  hydrosource_EIA[["eia_id"]] |>
  unique()

# %% Process EIA spreadsheets by year
EIA_hydro_netgen_and_freq =
  eia_years |>
  map_dfr(function(yr) {
    message(yr)
    file_name = eia_file_patterns[[as.character(yr)]]

    if (yr %in% 2001:2002) {
      EIA_data =
        read_xls(file_name, skip = 7) |>
        rename(eia_id = `Plant ID`) |>
        mutate(eia_id = as.integer(eia_id))

      EIA_hydro =
        EIA_data |>
        filter(
          eia_id %in% EIA_IDs_desired,
          `AER Fuel Type Code` == "HYC"
        ) |>
        select(
          eia_id,
          contains("Netgen"),
          `NET GENERATION (megawatthours)`
        ) |>
        clean_names()

      names(EIA_hydro) = names(EIA_hydro) |> substr(1, 10)

      return(
        tibble(eia_id = EIA_IDs_desired) |>
          left_join(EIA_hydro, by = "eia_id") |>
          mutate(across(where(is.character), as.numeric)) |>
          mutate(
            freq = NA_character_,
            year = !!yr
          )
      )
    }

    if (yr %in% 2003:2007) {
      EIA_data =
        read_xls(file_name, skip = 7) |>
        rename(eia_id = `Plant ID`)

      EIA_hydro =
        EIA_data |>
        select(
          eia_id,
          contains("Netgen"),
          type = contains("mover"),
          `NET GENERATION (megawatthours)`
        ) |>
        filter(eia_id %in% EIA_IDs_desired, type == "HY") |>
        select(-type) |>
        clean_names()

      names(EIA_hydro) = names(EIA_hydro) |> substr(1, 10)

      return(
        tibble(eia_id = EIA_IDs_desired) |>
          left_join(EIA_hydro, by = "eia_id") |>
          mutate(across(where(is.character), as.numeric)) |>
          mutate(
            freq = NA_character_,
            year = !!yr
          )
      )
    }

    if (yr %in% 2008:2024) {
      if (yr %in% 2008:2010) {
        EIA_data =
          read_xls(file_name, skip = 7) |>
          rename(eia_id = `Plant ID`)

        EIA_rep_freq = tibble(eia_id = EIA_IDs_desired, freq = NA_character_)
      }

      if (yr %in% 2011:2020) {
        EIA_data =
          read_xlsx(file_name, skip = 5, guess_max = 10e5) |>
          rename(eia_id = `Plant Id`)

        if (yr %in% c(2011, 2013)) {
          id_col_name = "EIA Plant Id"
          rf_name = "Reporting Frequency (Annual Or Monthly)"
        }
        if (yr %in% c(2012, 2014:2019)) {
          id_col_name = "Plant Id"
          rf_name = "Reporting\r\nFrequency"
        }
        if (yr == 2020) {
          id_col_name = "Plant Id"
          rf_name = "Respondent\r\nFrequency"
        }

        EIA_rep_freq =
          read_xlsx(file_name, skip = 4, sheet = "Page 6 Plant Frame") |>
          select(
            eia_id = one_of(id_col_name),
            freq = one_of(rf_name)
          )
      }

      if (yr %in% 2021:2024) {
        EIA_data =
          read_xlsx(file_name, skip = 5, guess_max = 10e5) |>
          rename(eia_id = `Plant Id`)

        id_col_name = "Plant Id"
        rf_name = if (yr %in% 2021:2022) "Respondent\r\nFrequency" else "Reporting\r\nFrequency"
        skip_rows = if (yr %in% 2021:2022) 4 else 3

        EIA_rep_freq =
          read_xlsx(file_name, skip = skip_rows, sheet = "Page 6 Plant Frame") |>
          select(
            eia_id = one_of(id_col_name),
            freq = one_of(rf_name)
          ) |>
          distinct(eia_id, .keep_all = TRUE)
      }

      EIA_hydro =
        EIA_data |>
        clean_names() |>
        select(
          eia_id,
          contains("netgen"),
          type = contains("mover"),
          net_generation_megawatthours
        ) |>
        filter(eia_id %in% EIA_IDs_desired, type == "HY") |>
        select(-type)

      names(EIA_hydro) = names(EIA_hydro) |> substr(1, 10)

      if (yr %in% 2022:2024) {
        EIA_hydro =
          EIA_hydro |>
          mutate(across(where(is.character), \(x) as.numeric(gsub("^\\.", "", x)))) |>
          group_by(eia_id) |>
          summarise(across(starts_with("net"), \(x) sum(x, na.rm = TRUE)))
      }

      return(
        tibble(eia_id = EIA_IDs_desired) |>
          left_join(EIA_hydro, by = "eia_id") |>
          mutate(across(where(is.character), \(x) as.numeric(gsub("^\\.", "", x)))) |>
          left_join(EIA_rep_freq, by = "eia_id") |>
          mutate(year = !!yr)
      )
    }
  })

# %% Exclude plants with duplicate EIA IDs
# CB added this to prevent a many-to-many join, hydrosource has some plants with the same eia_id,
# they are mostly small plants outside of the WECC, so we'll remove them. There is probably
# a better way to handle this. will this cause issues elsewhere?
eha_exclude =
  hydrosource_EIA |>
  count(eia_id) |>
  filter(n > 1) |>
  pull(eia_id)

# %% Diagnostic: check that annual totals correspond to reported annual
# fmt: skip
EIA_hydro_netgen_and_freq |>
  mutate(
    netgen_total = netgen_jan + netgen_feb + netgen_mar + netgen_apr +
      netgen_may + netgen_jun + netgen_jul + netgen_aug +
      netgen_sep + netgen_oct + netgen_nov + netgen_dec
  ) |>
  ggplot(aes(net_genera, netgen_total)) +
  geom_point() +
  facet_wrap(~year) +
  scale_x_continuous(trans = "log10") +
  scale_y_continuous(trans = "log10") +
  geom_abline(slope = 1)

# %% Convert to long format and apply quality filters
month_num = 1:12 |> `names<-`(tolower(month.abb))

eia_long =
  EIA_hydro_netgen_and_freq |>
  select(eia_id, year, starts_with("netgen"), -net_genera) |>
  pivot_longer(
    -c(eia_id, year),
    names_to = c("blah", "month"),
    names_sep = "_"
  ) |>
  select(-blah) |>
  mutate(month = month_num[month]) |>
  mutate(value = ifelse(value < 0, NA, value)) |>
  left_join(hydrosource_EIA, by = join_by(eia_id)) |>
  mutate(
    hours_per_month = 24 *
      days_in_month(fast_strptime(paste0(year, "-", month, "-", 1), "%Y-%m-%d"))
  ) |>
  mutate(EIA_MW = value / hours_per_month) |>
  # any month with average gen exceeding the nameplate
  # by more than 5%, set those months to NA, its around 1% of points
  mutate(value = ifelse(EIA_MW > 1.05 * CH_MW, NA, value)) |>
  distinct(eia_id, year, month, .keep_all = TRUE)

# %% Identify plants to exclude
# find eia plants with less than 12 months of data, exclude those
eia_exclude1 =
  eia_long |>
  na.omit() |>
  group_by(eia_id) |>
  count() |>
  filter(n < 12) |>
  pull(eia_id)

# find eia plants with no data, exclude those too
eia_exclude2 =
  eia_long |>
  group_by(eia_id) |>
  summarise(all_na = all(is.na(value))) |>
  filter(all_na) |>
  pull(eia_id) |>
  unique()

# %% Create final wide format output
eia_wide =
  eia_long |>
  mutate(month = month.abb[month]) |>
  pivot_wider(
    id_cols = c(eia_id, year),
    names_from = month,
    values_from = value
  ) |>
  filter(!(eia_id %in% c(eha_exclude, eia_exclude1, eia_exclude2))) |>
  group_by(eia_id, year) |>
  arrange(eia_id, year) |>
  left_join(
    EIA_hydro_netgen_and_freq |>
      select(eia_id, year, freq, net_genera),
    by = join_by(eia_id, year)
  ) |>
  mutate(net_genera = ifelse(net_genera < 0, NA, net_genera)) |>
  mutate(
    netgen_annual = ifelse(
      is.na(net_genera),
      Jan + Feb + Mar + Apr + May + Jun + Jul + Aug + Sep + Oct + Nov + Dec,
      net_genera
    )
  ) |>
  select(-net_genera) |>
  left_join(hydrosource_EIA, by = "eia_id") |>
  rename(
    state = State,
    nameplate_MW = CH_MW
  ) |>
  distinct(eia_id, year, .keep_all = TRUE) |>
  relocate(
    eia_id,
    EHA_PtID,
    year,
    plant,
    state,
    nameplate_MW,
    freq,
    netgen_annual
  )

# %% Write output
eia_wide |>
  write_csv(output_file)

# %% Diagnostics
EIA_hydro_netgen_and_freq |>
  filter(!(eia_id == 3437 & netgen_jan == 0)) |>
  count(year, freq) |>
  bind_rows(tibble(
    year = rep(2001:2011, each = 2),
    freq = rep(c("A", "M"), 11),
    n = 0
  ))

states_with_most_plants =
  hydrosource_EIA |>
  count(State) |>
  arrange(-n) |>
  pull(State) |>
  head(20)

states_with_most_cap =
  hydrosource_EIA |>
  group_by(State) |>
  summarise(x = sum(CH_MW, na.rm = TRUE)) |>
  arrange(-x) |>
  pull(State) |>
  head(50)

# %% Plot: plant count by reporting frequency and state
p_plant_count =
  EIA_hydro_netgen_and_freq |>
  filter(year > 2013) |>
  mutate(freq = if_else(freq == "AM" | freq == "AM/A", "A", freq)) |>
  left_join(hydrosource_EIA, by = "eia_id", relationship = "many-to-many") |>
  count(year, State, freq) |>
  filter(State %in% states_with_most_cap) |>
  ggplot(aes(year, n, fill = freq)) +
  geom_bar(stat = "identity") +
  facet_wrap(~State, scales = "free_y") +
  theme_minimal() +
  labs(title = "Plant count by reporting frequency", y = "Count", x = "Year")

ggsave("plots/eia_plant_count_by_freq.png", p_plant_count, width = 12, height = 10)

# %% Plot: capacity by reporting frequency and state
p_capacity =
  EIA_hydro_netgen_and_freq |>
  filter(year > 2013) |>
  mutate(freq = if_else(freq == "AM" | freq == "AM/A", "A", freq)) |>
  left_join(hydrosource_EIA, by = "eia_id", relationship = "many-to-many") |>
  group_by(State, year, freq) |>
  summarise(cap = sum(CH_MW), .groups = "drop") |>
  filter(State %in% states_with_most_cap) |>
  ggplot(aes(year, cap, fill = freq)) +
  geom_bar(stat = "identity") +
  facet_wrap(~State, scales = "free_y") +
  theme_minimal() +
  labs(title = "Capacity by reporting frequency", y = "Capacity (MW)", x = "Year")

ggsave("plots/eia_capacity_by_freq.png", p_capacity, width = 12, height = 10)

# %% Check annual capacity by reporting frequency
# fmt: skip
EIA_hydro_netgen_and_freq |>
  filter(year > 2013) |>
  mutate(
    netgen_total = netgen_jan + netgen_feb + netgen_mar + netgen_apr +
      netgen_may + netgen_jun + netgen_jul + netgen_aug +
      netgen_sep + netgen_oct + netgen_nov + netgen_dec
  ) |>
  select(netgen_total, eia_id, freq, year) |>
  left_join(hydrosource_EIA, by = join_by(eia_id), relationship = "many-to-many") |>
  group_by(year, freq) |>
  summarise(x = sum(CH_MW, na.rm = TRUE), .groups = "drop") |>
  mutate(xx = x / sum(x)) |>
  filter(freq == "M")

# %% Check for complete years
# fmt: skip
EIA_hydro_netgen_and_freq |>
  filter(year > 2013) |>
  mutate(
    netgen_total = netgen_jan + netgen_feb + netgen_mar + netgen_apr +
      netgen_may + netgen_jun + netgen_jul + netgen_aug +
      netgen_sep + netgen_oct + netgen_nov + netgen_dec
  ) |>
  select(netgen_total, eia_id, freq, year) |>
  filter(!is.na(netgen_total)) |>
  count(eia_id)
