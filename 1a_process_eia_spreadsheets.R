# ==============================================================================
# RectifHyd: 1a_process_eia_spreadsheets.R
# ==============================================================================
#
#   Extract and process monthly hydropower net generation data from EIA-923
#   (and historical EIA-906/920) spreadsheets. This script filters for
#   hydropower plants tracked in ORNL's Existing Hydropower Assets (EHA)
#   database and handles the varying file formats across years (2001-present).
#
# Inputs:
#   - EIA-923 spreadsheets (data/EIA-923/) - annual generation data by plant
#     - Unzip EIA zip files here without modification
#   - ORNL EHA database (data/ORNL_EHAHydro_Plant_*) - plant reference data
#
# Outputs:
#   - Output_1_EIA_MWh.csv - compiled monthly generation from EIA
#   - Diagnostic plots are created in the plots/ directory
#
# Notes:
#   - EIA reporting frequency:
#     - "M" = monthly reported values, "A" = annually reported values
#     - Any monthly values not reported as M may have been imputed by EIA
#
# Authors: Sean Turner
#          Cameron Bracken (cameron.bracken@pnnl.gov)
#
# Version History:
#   v1.0.0 - ST - Original version
#   v1.2.1 - CB - Oct 2023 update with EIA data through 2022
#   v1.3.0 - CB - May 2024 update through 2022 (2023 EIA data was incomplete, not used)
#   v1.4.0 - CB - Jan 2026 update with EIA data through 2024
#   v1.4.1 - CB - Dec 2026 bug fixes (all-NA sum-to-zero, dot parsing, multi-row HY, open upper year bounds)
#   v1.5.0 - CB - Dec 2026 final release extending through 2025 using EIA-923 2025 Final data
#
# Data Sources:
#   - EIA-923: https://www.eia.gov/electricity/data/eia923/
#   - ORNL EHA: https://hydrosource.ornl.gov/data/datasets/eha-capacity-factor-plant-database-2005-2024/
# ==============================================================================

# %% Libraries and options
library(conflicted)
conflicted::conflicts_prefer(dplyr::filter)
library(readxl)
library(tidyverse)
import::from(janitor, clean_names)
library(renv)

options(
  readr.show_progress = FALSE,
  readr.show_col_types = FALSE,
  pillar.width = 1000
)

# %% renv
## initial setup
# install.packages('renv')
# renv::init()
# vignette('renv')
# renv::snapshot()

renv::load()

# %% File paths and settings
eha_version <- "2024"
eia_years <- 2001:2025

eha_files <- list(
  `2021` = "data/ORNL_EHAHydro_Plant_FY2021/ORNL_EHAHydroPlant_FY2021_revised.xlsx",
  `2022` = "data/ORNL_EHAHydro_Plant_FY2022/ORNL_EHAHydro_Plant_FY2022.xlsx",
  `2023` = "data/ORNL_EHAHydro_Plant_FY2023_rev/ORNL_EHAHydroPlant_FY2023_rev.xlsx",
  `2024` = "data/ORNL_EHAHydroPlant_PublicFY2024.xlsx"
)

eia_file_patterns <- list(
  `2001` = "data/EIA-923/f906920_2001/f906920_2001.xls",
  `2002` = "data/EIA-923/f906920_2002/f906920_2002.xls",
  `2003` = "data/EIA-923/f906920_2003/f906920_2003.xls",
  `2004` = "data/EIA-923/f906920_2004/f906920_2004.xls",
  `2005` = "data/EIA-923/f906920_2005/f906920_2005.xls",
  `2006` = "data/EIA-923/f906920_2006/f906920_2006.xls",
  `2007` = "data/EIA-923/f906920_2007/f906920_2007.xls",
  `2008` = "data/EIA-923/f923_2008/EIA923 SCHEDULES 2008.xls",
  `2009` = "data/EIA-923/f923_2009/EIA923 SCHEDULES 2009.xls",
  `2010` = "data/EIA-923/f923_2010/EIA923 SCHEDULES 2010.xls",
  `2011` = "data/EIA-923/f923_2011/EIA923 SCHEDULES 2011.xlsx",
  `2012` = "data/EIA-923/f923_2012/EIA923 SCHEDULES 2012.xlsx",
  `2013` = "data/EIA-923/f923_2013/EIA923 SCHEDULES 2013.xlsx",
  `2014` = "data/EIA-923/f923_2014/EIA923 SCHEDULES 2014.xlsx",
  `2015` = "data/EIA-923/f923_2015/EIA923 SCHEDULES 2015.xlsx",
  `2016` = "data/EIA-923/f923_2016/EIA923 SCHEDULES 2016.xlsx",
  `2017` = "data/EIA-923/f923_2017/EIA923 SCHEDULES 2017.xlsx",
  `2018` = "data/EIA-923/f923_2018/EIA923 SCHEDULES 2018.xlsx",
  `2019` = "data/EIA-923/f923_2019/EIA923 SCHEDULES 2019.xlsx",
  `2020` = "data/EIA-923/f923_2020/EIA923 SCHEDULES 2020.xlsx",
  `2021` = "data/EIA-923/f923_2021/EIA923_Schedules_2_3_4_5_M_12_2021_Final_Revision.xlsx",
  `2022` = "data/EIA-923/f923_2022/EIA923_Schedules_2_3_4_5_M_12_2022_Final.xlsx",
  `2023` = "data/EIA-923/f923_2023/EIA923_Schedules_2_3_4_5_M_12_2023_Final_Revision.xlsx",
  `2024` = "data/EIA-923/f923_2024/EIA923_Schedules_2_3_4_5_M_12_2024_Final.xlsx",
  `2025` = "data/EIA-923/f923_2025/EIA923_Schedules_2_3_4_5_M_12_2025_Final.xlsx"
)

parse_eia_numeric <- function(x) {
  if (is.character(x)) {
    as.numeric(na_if(trimws(x), "."))
  } else {
    as.numeric(x)
  }
}

sum_preserve_na <- function(x) {
  if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
}

output_file <- "output/Output_1_EIA_MWh.csv"

# %% Load HydroSource EHA data
eha_eia <-
  read_xlsx(eha_files[[eha_version]], sheet = "Operational", .name_repair = "unique_quiet") |>
  select(
    eha_ptid = EHA_PtID,
    plant = PtName,
    eia_id = EIA_PtID,
    state = State,
    nameplate_mw = CH_MW
  ) |>
  mutate(eia_id = as.integer(eia_id)) |>
  filter(!is.na(eia_id)) |>
  filter(!eia_id %in% (pick(everything()) |> filter(duplicated(eia_id)) |> pull(eia_id)))

eia_ids_desired <-
  eha_eia[["eia_id"]] |>
  unique()

# %% Process EIA spreadsheets by year
eia_hydro_netgen_and_freq <-
  eia_years |>
  map_dfr(function(yr) {
    message(yr)
    file_name <- eia_file_patterns[[as.character(yr)]]

    if (yr %in% 2001:2002) {
      eia_data <-
        read_xls(file_name, skip = 7, .name_repair = "unique_quiet") |>
        rename(eia_id = `Plant ID`) |>
        mutate(eia_id = as.integer(eia_id))

      eia_hydro <-
        eia_data |>
        filter(
          eia_id %in% eia_ids_desired,
          `AER Fuel Type Code` == "HYC"
        ) |>
        select(
          eia_id,
          contains("Netgen"),
          `NET GENERATION (megawatthours)`
        ) |>
        clean_names()

      names(eia_hydro) <- names(eia_hydro) |> substr(1, 10)

      eia_hydro <-
        eia_hydro |>
        mutate(across(starts_with("net"), parse_eia_numeric)) |>
        group_by(eia_id) |>
        summarise(across(starts_with("net"), sum_preserve_na), .groups = "drop")

      return(
        tibble(eia_id = eia_ids_desired) |>
          left_join(eia_hydro, by = "eia_id") |>
          mutate(
            freq = NA_character_,
            year = !!yr
          )
      )
    }

    if (yr %in% 2003:2007) {
      eia_data <-
        read_xls(file_name, skip = 7, .name_repair = "unique_quiet") |>
        rename(eia_id = `Plant ID`)

      eia_hydro <-
        eia_data |>
        select(
          eia_id,
          contains("Netgen"),
          type = contains("mover"),
          `NET GENERATION (megawatthours)`
        ) |>
        filter(eia_id %in% eia_ids_desired, type == "HY") |>
        select(-type) |>
        clean_names()

      names(eia_hydro) <- names(eia_hydro) |> substr(1, 10)

      eia_hydro <-
        eia_hydro |>
        mutate(across(starts_with("net"), parse_eia_numeric)) |>
        group_by(eia_id) |>
        summarise(across(starts_with("net"), sum_preserve_na), .groups = "drop")

      return(
        tibble(eia_id = eia_ids_desired) |>
          left_join(eia_hydro, by = "eia_id") |>
          mutate(
            freq = NA_character_,
            year = !!yr
          )
      )
    }

    if (yr >= 2008) {
      if (yr %in% 2008:2010) {
        eia_data <-
          read_xls(file_name, skip = 7, .name_repair = "unique_quiet") |>
          rename(eia_id = `Plant ID`)

        eia_rep_freq <- tibble(eia_id = eia_ids_desired, freq = NA_character_)
      }

      if (yr %in% 2011:2020) {
        eia_data <-
          read_xlsx(file_name, skip = 5, guess_max = 10e5, .name_repair = "unique_quiet") |>
          rename(eia_id = `Plant Id`)

        if (yr %in% c(2011, 2013)) {
          id_col_name <- "EIA Plant Id"
          rf_name <- "Reporting Frequency (Annual Or Monthly)"
        }
        if (yr %in% c(2012, 2014:2019)) {
          id_col_name <- "Plant Id"
          rf_name <- "Reporting\r\nFrequency"
        }
        if (yr == 2020) {
          id_col_name <- "Plant Id"
          rf_name <- "Respondent\r\nFrequency"
        }

        eia_rep_freq <-
          read_xlsx(
            file_name,
            skip = 4,
            sheet = "Page 6 Plant Frame",
            .name_repair = "unique_quiet"
          ) |>
          select(
            eia_id = one_of(id_col_name),
            freq = one_of(rf_name)
          ) |>
          distinct(eia_id, .keep_all = TRUE)
      }

      if (yr >= 2021) {
        eia_data <-
          read_xlsx(file_name, skip = 5, guess_max = 10e5, .name_repair = "unique_quiet") |>
          rename(eia_id = `Plant Id`)

        id_col_name <- "Plant Id"
        rf_name <- "Respondent\r\nFrequency"
        skip_rows <- 4

        eia_rep_freq <-
          read_xlsx(
            file_name,
            skip = skip_rows,
            sheet = "Page 6 Plant Frame",
            .name_repair = "unique_quiet"
          ) |>
          select(
            eia_id = one_of(id_col_name),
            freq = one_of(rf_name)
          ) |>
          distinct(eia_id, .keep_all = TRUE)
      }

      eia_hydro <-
        eia_data |>
        clean_names() |>
        select(
          eia_id,
          contains("netgen"),
          type = contains("mover"),
          net_generation_megawatthours
        ) |>
        filter(eia_id %in% eia_ids_desired, type == "HY") |>
        select(-type)

      names(eia_hydro) <- names(eia_hydro) |> substr(1, 10)

      eia_hydro <-
        eia_hydro |>
        mutate(across(starts_with("net"), parse_eia_numeric)) |>
        group_by(eia_id) |>
        summarise(across(starts_with("net"), sum_preserve_na), .groups = "drop")

      return(
        tibble(eia_id = eia_ids_desired) |>
          left_join(eia_hydro, by = "eia_id") |>
          left_join(eia_rep_freq, by = "eia_id") |>
          mutate(year = !!yr)
      )
    }
  })

# %% Exclude plants with duplicate EIA IDs
# CB added this to prevent a many-to-many join, hydrosource has some plants with the same eia_id,
# they are mostly small plants outside of the WECC, so we'll remove them. There is probably
# a better way to handle this. will this cause issues elsewhere?
eha_exclude <-
  eha_eia |>
  count(eia_id) |>
  filter(n > 1) |>
  pull(eia_id)

# %% Diagnostic: check that annual totals correspond to reported annual
# fmt: skip
eia_hydro_netgen_and_freq |>
  mutate(
    netgen_total = netgen_jan + netgen_feb + netgen_mar + netgen_apr +
      netgen_may + netgen_jun + netgen_jul + netgen_aug +
      netgen_sep + netgen_oct + netgen_nov + netgen_dec
  ) |>
  filter(netgen_total>0) |> 
  ggplot(aes(net_genera, netgen_total)) +
  geom_point() +
  facet_wrap(~year) +
  scale_x_continuous(trans = "log10") +
  scale_y_continuous(trans = "log10") +
  geom_abline(slope = 1)

# %% Convert to long format and apply quality filters

month_num <- 1:12 |> `names<-`(tolower(month.abb))

eia_long <-
  eia_hydro_netgen_and_freq |>
  select(eia_id, year, starts_with("netgen"), -net_genera) |>
  pivot_longer(
    -c(eia_id, year),
    names_to = c("blah", "month"),
    names_sep = "_"
  ) |>
  select(-blah) |>
  mutate(month = month_num[month]) |>
  mutate(value = ifelse(value < 0, NA, value)) |>
  left_join(eha_eia, by = join_by(eia_id)) |>
  mutate(
    hours_per_month = 24 *
      days_in_month(fast_strptime(paste0(year, "-", month, "-", 1), "%Y-%m-%d"))
  ) |>
  mutate(eia_mw = value / hours_per_month) |>
  # any month with average gen exceeding the nameplate
  # by more than 5%, set those months to NA, its around 1% of points
  mutate(value = ifelse(eia_mw > 1.05 * nameplate_mw, NA, value)) |>
  distinct(eia_id, year, month, .keep_all = TRUE)

# %% Identify plants to exclude
# find eia plants with less than 12 months of data, exclude those
eia_exclude1 <-
  eia_long |>
  na.omit() |>
  group_by(eia_id) |>
  count() |>
  filter(n < 12) |>
  pull(eia_id)

# find eia plants with no data, exclude those too
eia_exclude2 <-
  eia_long |>
  group_by(eia_id) |>
  summarise(all_na = all(is.na(value))) |>
  filter(all_na) |>
  pull(eia_id) |>
  unique()

# %% Create final wide format output
eia_wide <-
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
    eia_hydro_netgen_and_freq |>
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
  left_join(eha_eia, by = "eia_id") |>
  distinct(eia_id, year, .keep_all = TRUE) |>
  relocate(
    eia_id,
    eha_ptid,
    year,
    plant,
    state,
    nameplate_mw,
    freq,
    netgen_annual
  )

# %% Write output
eia_wide |>
  write_csv(output_file)

# %% Diagnostics
eia_hydro_netgen_and_freq |>
  ggplot() +
  geom_bar(aes(year, fill = freq)) +
  labs(
    y = 'Number of plants',
    title = 'EIA reporting frequency by year',
    subtitle = paste0(
      '    A=Annual, M=Monthly, NA=Missing information\n',
      '    AM or AM/A=Mixed Annual and Monthly for different data'
    )
  )
ggsave('plots/eia_reporting_frequency.png', width = 6, height = 4)

states_with_most_plants <-
  eha_eia |>
  count(state) |>
  arrange(-n) |>
  pull(state) |>
  head(20)

states_with_most_cap <-
  eha_eia |>
  group_by(state) |>
  summarise(x = sum(nameplate_mw, na.rm = TRUE)) |>
  arrange(-x) |>
  pull(state) |>
  head(50)

# %% Plot: plant count by reporting frequency and state

eia_hydro_netgen_and_freq |>
  filter(year > 2013) |>
  mutate(freq = if_else(freq == "AM" | freq == "AM/A", "A", freq)) |>
  left_join(eha_eia, by = "eia_id", relationship = "many-to-many") |>
  count(year, state, freq) |>
  filter(state %in% states_with_most_cap) |>
  ggplot(aes(year, n, fill = freq)) +
  geom_bar(stat = "identity") +
  facet_wrap(~state, scales = "free_y") +
  theme_minimal() +
  labs(title = "Plant count by reporting frequency", y = "Count", x = "Year")

ggsave("plots/eia_plant_count_by_freq.png", width = 12, height = 10)

# %% Plot: capacity by reporting frequency and state

eia_hydro_netgen_and_freq |>
  filter(year > 2013) |>
  mutate(freq = if_else(freq == "AM" | freq == "AM/A", "A", freq)) |>
  left_join(eha_eia, by = "eia_id", relationship = "many-to-many") |>
  group_by(state, year, freq) |>
  summarise(cap = sum(nameplate_mw), .groups = "drop") |>
  filter(state %in% states_with_most_cap) |>
  ggplot(aes(year, cap, fill = freq)) +
  geom_bar(stat = "identity") +
  facet_wrap(~state, scales = "free_y") +
  theme_minimal() +
  labs(title = "Capacity by reporting frequency", y = "Capacity (MW)", x = "Year")

ggsave("plots/eia_capacity_by_freq.png", width = 12, height = 10)

# %% Check annual capacity against EHA
# fmt: skip
eia_hydro_netgen_and_freq |>
  filter(year > 2013) |>
  mutate(
    netgen_total = netgen_jan + netgen_feb + netgen_mar + netgen_apr +
      netgen_may + netgen_jun + netgen_jul + netgen_aug +
      netgen_sep + netgen_oct + netgen_nov + netgen_dec
  ) |>
  select(netgen_total, eia_id, freq, year) |>
  left_join(eha_eia, by = join_by(eia_id), relationship = "many-to-many") |>
  group_by(year, freq) |>
  summarise(x = sum(nameplate_mw, na.rm = TRUE), .groups = "drop") |>
  mutate(xx = x / sum(x)) |>
  filter(freq == "M")

# %% Check for complete years
# fmt: skip
eia_hydro_netgen_and_freq |>
  filter(year > 2013) |>
  mutate(
    netgen_total = netgen_jan + netgen_feb + netgen_mar + netgen_apr +
      netgen_may + netgen_jun + netgen_jul + netgen_aug +
      netgen_sep + netgen_oct + netgen_nov + netgen_dec
  ) |>
  select(netgen_total, eia_id, freq, year) |>
  filter(!is.na(netgen_total)) |>
  count(eia_id)
