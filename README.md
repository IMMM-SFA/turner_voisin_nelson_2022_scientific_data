---
toc-title: Table of contents
---

- [RectifHyd v1.5.0 -- Monthly hydropower generation estimates for 1,500
  hydroelectric power plants in the United
  States](#rectifhyd-v1.5.0-monthly-hydropower-generation-estimates-for-1500-hydroelectric-power-plants-in-the-united-states){#toc-rectifhyd-v1.5.0-monthly-hydropower-generation-estimates-for-1500-hydroelectric-power-plants-in-the-united-states}
  - [Overview](#overview){#toc-overview}
  - [New in version
    v1.5.0](#new-in-version-v1.5.0){#toc-new-in-version-v1.5.0}
  - [Direct data
    download](#direct-data-download){#toc-direct-data-download}
  - [Using the data](#using-the-data){#toc-using-the-data}
  - [Methodology](#methodology){#toc-methodology}
    - [Disaggregation
      approach](#disaggregation-approach){#toc-disaggregation-approach}
    - [Flow proxy
      priority](#flow-proxy-priority){#toc-flow-proxy-priority}
    - [QA/QC](#qaqc){#toc-qaqc}
  - [Reproduce
    RectifHyd](#reproduce-rectifhyd){#toc-reproduce-rectifhyd}
  - [Required input
    data](#required-input-data){#toc-required-input-data}
    - [Data downloaded at
      runtime](#data-downloaded-at-runtime){#toc-data-downloaded-at-runtime}
  - [R package
    dependencies](#r-package-dependencies){#toc-r-package-dependencies}
  - [History](#history){#toc-history}
  - [Contacts](#contacts){#toc-contacts}
  - [Related datasets and
    resources](#related-datasets-and-resources){#toc-related-datasets-and-resources}
    - [Datasets produced by this
      project](#datasets-produced-by-this-project){#toc-datasets-produced-by-this-project}
    - [Alternative and complementary hydropower
      datasets](#alternative-and-complementary-hydropower-datasets){#toc-alternative-and-complementary-hydropower-datasets}
    - [Streamflow data
      sources](#streamflow-data-sources){#toc-streamflow-data-sources}
    - [Tools and software](#tools-and-software){#toc-tools-and-software}
    - [Publications](#publications){#toc-publications}
  - [License](#license){#toc-license}
  - [Citation](#citation){#toc-citation}
  - [Authors](#authors){#toc-authors}
  - [Corresponding
    authors](#corresponding-authors){#toc-corresponding-authors}
  - [References](#references){#toc-references}

# RectifHyd v1.5.0 -- Monthly hydropower generation estimates for 1,500 hydroelectric power plants in the United States

> **Final release notice:** Version 1.5.0 (2001-2025) is expected to be
> the final release of RectifHyd. Future US hydropower generation
> disaggregation development is moving to **BARD** (Bayesian
> Annual-to-Monthly/Weekly Regional Disaggregation), which addresses
> structural limitations in RectifHyd's flow-proxy smoothing and
> flat-profile fallback behavior.

## Overview

This dataset provides a consistent set of monthly hydropower generation
for the US that reflects the local hydrologic cycle. The US Energy
Information Administration (EIA) publishes monthly and annual generation
data at most hydroelectric generation facilities as part of the EIA form
923. When monthly data is not reported, the agency uses a statistical
method for disaggregating annual generation data to monthly. This
approach does not represent the seasonal hydrologic cycle well enough
for hydropower modeling or energy system studies. The RectifHyd dataset
was developed to address this issue, it uses measurements of streamflow
and reservoir outflows to disaggregate annual generation to monthly from
2001 through the end of 2025 for about 1500 plants in the US.

## New in version v1.5.0

- Extended the dataset through the end of **2025** (2001-2025) using the
  EIA-923 2025 Final release and updated streamflow/release observations
- Included compressed Parquet release `output/RectifHyd_v1.5.0.parquet`
  directly in the repository for easier replication
- Includes all v1.4.1 bug fixes and methodological cleanups:
  - Removed the legacy 0.25 single-month fraction cap during smoothing
    (enforcing only the physical nameplate capacity limit)
  - Post-2020 ResOpsUS plants fall back to HUC4 USGS gauge flows for
    2021-2025 instead of repeating static imputed climatology
  - Fixed scaling-overwrite bug, stale EIA imputation cache, negative
    gauge flows, NWD duplicate timestamps, Q90 spill cap on total plant
    outflow, 2022-2025 all-`NA` sum-to-zero bug, and HILARRI `NA`
    parsing
  - Migrated USGS retrieval to the modern
    `dataRetrieval::read_waterdata_daily()` OGC API (replacing legacy
    NWIS endpoints slated for retirement in Feb 2027)
  - Added deterministic `missRanger` seeds, date-coverage cache
    validation, and automated QA assertions

See the [History](#history) section below for the details about the
older versions.

## Direct data download

In R:

``` r
readr::read_csv("https://data.pnl.gov/group/478/nodes/data-upload/38451") #or read.csv
```

In Python:

``` python
import pandas as pd
pd.read_csv("https://data.pnl.gov/group/478/nodes/data-upload/38451")
```

## Using the data

The dataset is available in tabular CSV and compressed Parquet
(`output/RectifHyd_v1.5.0.parquet`, tracked in this repository) formats
with the following columns:

- `eia_id`: Plant ID used by the Energy Information Administration. Note
  that some hydropower plants have multiple eia_ids for reporting
  purposes, eg. Hoover Dam.
- `eha_ptid`: Plant ID from ORNL Existing Hydropower Assets (EHA)
  database.
- `plant`: Plant name.
- `state`: State in which the plant is located (two letter
  abbreviation).
- `date`: Date of the first day of the month (YYYY-MM-DD format).
- `year`: Year of generation.
- `month`: Month of generation.
- `monthi`: Numeric month index (1-12).
- `nameplate_mw`: Nameplate capacity of the plant in megawatts.
- `eia_fraction`: Disaggregation fraction (a.k.a. proportion or weight)
  computed based on EIA data for annual to monthly disaggregation.
- `eia_mwh`: Monthly net energy estimate from EIA-923. A small number of
  these values are imputed for comparison purposes.
- `eia_monthly_imputed`: Flag indicating that a monthly data value was
  imputed and was originally missing from the EIA 923 data or determined
  to be erroneous during the QA/QC process. Imputation of monthly EIA
  generation values was introduced in version 1.3.
- `eia_obs_freq`: Denotes the observation frequency noted in EIA-923
  data, "A"=Annual, "M"=Monthly, "NA"=Missing information, "AM" or
  "AM/A"=Mixed Annual and Monthly for different reported data.
- `rectifhyd_fraction`: Updated disaggregation fraction for annual to
  monthly generation.
- `rectifhyd_mwh`: "RectifHyd" monthly net energy estimate.
- `rectifhyd_method`: Denotes data used to disaggregate annual
  generation (e.g., total_plant_outflow, turbine_release, huc4_flow).
- `smoothed`: Flag indicating that monthly disaggregation fractions for
  the year were smoothed during the QA/QC process. Smoothing is applied
  if any monthly generation exceeds 105% of the plant's nameplate
  capacity.
- `scaled`: Flag indicating that monthly generation was scaled during
  the QA/QC process. Scaling is applied only when smoothing is not
  sufficient to keep monthly generation within nameplate capacity.
  Scaling preserves the monthly generation shape while ensuring peak
  monthly generation does not exceed nameplate capacity. Introduced in
  version 1.3.0.
- `use_eia_monthly`: Flag indicating whether to use the original EIA
  monthly data instead of RectifHyd in the case that reliable monthly
  generation data is available.
- `recommended_data`: The recommended data source to use, either
  "rectifhyd" or "eia" for specific plant/year.
- `n_hours`: Number of hours in the month.
- `recommended_mwh`: The recommended monthly generation value based on
  the recommended_data column.

## Methodology

### Disaggregation approach

The core idea behind RectifHyd is that annual EIA-923 generation totals
are reliable, but the EIA's statistical disaggregation to monthly
resolution does not reflect the seasonal hydrologic cycle. By using
observed streamflow or reservoir releases as a proxy for temporal
generation patterns, we can produce monthly values that honor both the
annual total and the local hydrology.

For each plant-year the disaggregation works as follows:

1.  Obtain a daily flow time series from the best available proxy (see
    priority below)
2.  Aggregate daily flow to monthly totals
3.  Compute monthly fractions:
    `fraction_m = monthly_flow_m / annual_flow`
4.  Apply fractions to the annual generation total:
    `gen_m = fraction_m * annual_gen`

### Flow proxy priority

Not all plants have the same quality of flow data available. The
following sources are used in order of preference:

1.  **Turbine release** -- Direct measurement of water passing through
    turbines at the dam, providing the best possible proxy for
    generation. Sourced from USGS NWIS, CDEC, RISE, NWD, CDSS, PNH, or
    MBH.
2.  **Total plant outflow** -- Measurement of total outflow (turbine +
    spill) at the dam. Capped at the 90th percentile to reduce the
    influence of spill events. Sourced from USGS NWIS, ResOpsUS, NWD, or
    CDEC.
3.  **Representative basin gauge** -- USGS stream gauge downstream of
    the dam or in the same basin, reflecting similar seasonal patterns.
    Identified manually via the `flow_to_EIA_crosswalk.csv` mapping.
4.  **ResOpsUS reservoir release** -- Modeled/observed reservoir outflow
    from the ResOpsUS dataset (2001-2020). Linked via HILARRI's mapping
    of EHA plant IDs to GRanD reservoir IDs. For 2021 onward, plants
    without gauge proxies fall back to HUC4 watershed flow.
5.  **HUC4 watershed flow** -- Monthly mean discharge from a
    representative USGS gauge for the 4-digit Hydrologic Unit Code
    (HUC4) containing the plant. This is the weakest proxy, as it
    assumes all plants in a watershed follow similar seasonal patterns.

### QA/QC

Several quality control steps are applied after disaggregation:

- **Smoothing**: If any monthly generation exceeds 105% of the plant's
  nameplate capacity, cyclic loess smoothing is applied to the monthly
  fractions (up to 50 iterations)
- **Scaling**: If smoothing alone is insufficient, monthly generation is
  scaled down so the peak month equals nameplate capacity while
  preserving the seasonal shape
- **Imputation**: Missing monthly EIA values are imputed using
  `missRanger` (random forest) across the gauge flow matrix to fill
  temporal gaps
- **Recommendation flag**: Each plant-month is flagged with whether to
  use the RectifHyd estimate or the original EIA monthly value, based on
  whether the plant reports monthly (EIA preferred) or annually
  (RectifHyd preferred)

## Reproduce RectifHyd

RectifHyd relies on a number of open and/or publicly available datasets.
The steps for reproducing the dataset from scratch are detailed below.

1.  Clone [this repo](https://code.pnnl.gov/grid-hydro/rectifhyd) to get
    all scripts.
2.  Download the following datasets and place them in the `data`
    directory:
    - [ResOpsUS](https://doi.org/10.5281/zenodo.5367383) \[2\]
    - [EIA-923](https://www.eia.gov/electricity/data/eia923/) \[3\] (all
      spreadsheets 2001 - 2025)
    - [HILARRI
      v3](https://hydrosource.ornl.gov/data/datasets/hilarri-v3/) \[4\]
    - [Existing Hydropower Assets (EHA)
      FY2024](https://doi.org/10.21951/EHA_FY2024/2344934) \[5\]
3.  Install R dependencies using renv:

``` r
install.packages("renv")
renv::restore()
```

4.  Run the following R scripts in the main directory to re-create this
    dataset:

- `1a_process_eia_spreadsheets.R` -- Process EIA-923 data releases
  (2001-2025), extract hydropower net generation, output clean data as
  .csv
- `1b_download_gauge_flow.R` -- Download daily streamflow and reservoir
  release data from multiple sources (USGS, CDEC, RISE, CDSS, PNH, MBH,
  NWD, ResOpsUS). Flow data is cached locally.
- `2a_disaggregate_using_release.R` -- Compute monthly fractions using
  reservoir releases from ResOpsUS and gauge-based turbine/total outflow
  data (\~180 plants)
- `2b_disaggregate_using_usgs.R` -- Compute monthly disaggregation
  fractions using HUC4 representative downstream USGS gauge flows
  (remaining \~1,300 plants)
- `3_combine_and_compute_monthly_generation.R` -- Combine release-based
  and HUC4-based disaggregation fractions, perform disaggregation of
  annual to monthly generation, apply QA/QC smoothing and scaling
- `4_create_final_file.R` -- Merge disaggregated generation with EIA
  metadata, apply recommendation logic, produce the final versioned
  RectifHyd CSV and Parquet files

## Required input data

The following external datasets must be downloaded and placed in the
`data/` directory before running the pipeline:

- **EIA-923** (2001-2025)
  - Annual and monthly generation data from EIA Form 923 (and earlier
    Form 906/920). Download all annual zip files and extract into
    subdirectories.
  - Location: `data/EIA-923/`
  - Download: [EIA-923](https://www.eia.gov/electricity/data/eia923/)
- **ResOpsUS** (v2.0)
  - Observed reservoir operations (storage, inflow, outflow) for \~700
    US reservoirs. Used as a proxy for reservoir release.
  - Location: `data/ResOpsUS/time_series_all/`
  - Download: [Zenodo](https://doi.org/10.5281/zenodo.5893641)
- **HILARRI** (v3)
  - Hydropower Infrastructure - LAkes, Reservoirs, and Rivers database.
    Provides the mapping between EHA plant IDs and GRanD reservoir IDs,
    plus HUC codes.
  - Location: `data/HILARRI_v3.csv`
  - Download: [HydroSource](https://doi.org/10.21951/HILARRI/2474802)
- **EHA** (FY2024)
  - Existing Hydropower Assets database from ORNL. Provides plant
    metadata including nameplate capacity, operating mode (Run-of-River
    vs Storage), state, and HUC codes.
  - Location: `data/ORNL_EHAHydroPlant_PublicFY2024.xlsx`
  - Download: [HydroSource](https://doi.org/10.21951/EHA_FY2024/2344934)

Additionally, the following files are included in the repository under
`data/gauge-inputs/`:

- `flow_to_EIA_crosswalk.csv` -- Maps each EIA plant ID to its preferred
  streamflow gauge station(s) and data source(s). This crosswalk was
  manually curated.
- `USGS_00060_HUC4.csv` -- Maps HUC4 watershed codes to representative
  USGS stream gauges.

### Data downloaded at runtime

The following data is downloaded automatically by scripts 1b and 2b (and
cached locally for subsequent runs):

- **USGS NWIS** -- Daily mean discharge at \~250 stream gauges
  (`dataRetrieval` R package)
- **California CDEC** -- Daily reservoir release/flow for California
  dams (`cder` R package)
- **Reclamation RISE** -- Daily flow data from Bureau of Reclamation
  facilities (RISE REST API)
- **Colorado CDSS** -- Daily streamflow from Colorado's Decision Support
  Systems (CDSS REST API)
- **Reclamation PNH** -- Daily flow from Pacific Northwest Hydromet,
  Columbia Basin (Hydromet web service)
- **Reclamation MBH** -- Daily flow from Missouri Basin Hydromet
  (Hydromet web service)
- **USACE NWD** -- Daily flow/release from Army Corps Northwestern
  Division dams (NWD Dataquery web service)

## R package dependencies

R dependencies are managed with `renv`. After cloning, run
`renv::restore()` to install all packages at their locked versions. Key
packages include:

- `tidyverse` -- Data manipulation and visualization
- `arrow` -- Reading and writing Parquet files
- `readxl` -- Reading EIA Excel spreadsheets
- `dataRetrieval` -- USGS NWIS streamflow data retrieval
- `cder` -- California CDEC data retrieval
- `missRanger` -- Random forest imputation for missing streamflow values
- `starfit` -- Seasonal reservoir operations (used for ResOpsUS
  reservoir ID lookups)
- `janitor` -- Column name cleaning
- `renv` -- Reproducible R package management

## History

The original RectifHyd disaggregation procedure was conceived by
Nathalie Voisin and implemented by Sean Turner (now at ORNL) around 2022
at PNNL and a journal paper \[1\] detailing the 1.0.0 release, the
methodology, validation and dataset structure was published in 2023.
Since then the dataset and codebase has been updated and maintained by
Cameron Bracken with additions by Daniel Broman. The versions and their
features are detailed in the table below.

- **1.5.0** (Dec 2026) -- 2001-2025. Final release extending through
  2025 using EIA-923 2025 Final data, migrated to USGS Water Data OGC
  API (`read_waterdata_daily()`), includes all v1.4.1 bug fixes.
- **1.4.1** (Dec 2026) -- 2001-2024. Bug fix release: removed 0.25
  monthly fraction cap, added post-2020 ResOpsUS-to-HUC4 fallback, fixed
  scaling overwrite, stale EIA cache, negative gauge flows, NWD
  duplicate timestamps, and 2022-2024 all-NA sum-to-zero bug.
- **[1.4.0](https://data.pnl.gov/group/478/nodes/dataset/38450)**
  (Jan 2026) -- 2001-2024. Proxies: turbine release, total outflow,
  representative gage data, ResOps, HUC4 gage flow. Extended to 2024,
  lowercase column names, code cleanup.
- **[1.3.0](https://zenodo.org/records/11584567)** (Jun 2024) --
  2001-2022. Proxies: turbine release, total outflow, representative
  gage data, ResOps, HUC4 gage flow. Expanded sources of proxy flow data
  and improved handling of missing and bad data.
- **[1.2.1](https://zenodo.org/records/10011017)** (Oct 2023) --
  2001-2022. Proxies: ResOps, HUC4 gage flow. Bug fix release.
- **[1.2.0](https://zenodo.org/records/8422075)** (Oct 2023) --
  2001-2022. Proxies: ResOps, HUC4 gage flow. Extended dataset to 2022.
- **1.1.0** -- 2001-2020. Proxies: ResOps, HUC4 gage flow. Not publicly
  released.
- **[1.0.1](https://zenodo.org/records/6975363)** (Aug 2022) --
  2001-2020. Proxies: ResOps, HUC4 gage flow. Bug fix release.
- **[1.0.0](https://zenodo.org/records/6607825)** (Jun 2022) --
  2001-2020. Proxies: ResOps, HUC4 gage flow. Initial release.

![](plots/data_source_comparison.png)

## Contacts

For questions about the datasets please feel free to contact us:

Version 1.1 through 1.4 - cameron.bracken@pnnl.gov,
nathalie.voisin@pnnl.gov

Version 1.0, 1.0.1 - sean.turner@ornl.gov, nathalie.voisin@pnnl.gov

## Related datasets and resources

### Datasets produced by this project

- [B1-data v1.4](https://data.pnl.gov/group/478/nodes/dataset/38594) --
  An extension of RectifHyd that adds weekly disaggregation and
  hydropower operational constraints (p_min, p_max, ADOR). Intended for
  use in grid models (PCMs/CEMs). B1-data uses RectifHyd as its primary
  monthly generation input.

### Alternative and complementary hydropower datasets

- [RectifHydPlus
  v1.1](https://hydrosource.ornl.gov/data/datasets/rectifhydplus_v1-1/)
  -- An alternative monthly hydropower generation dataset created by
  Sean Turner at ORNL. Covers \~593 plants with nameplate capacity \>10
  MW from 1980-2019 using additional data sources including DayFlow
  simulated streamflow, ISTARF reservoir simulation, and direct EIA
  spreadsheet reading. See [Turner
  2025](https://www.nature.com/articles/s41597-025-05323-y).
- [ORNL Existing Hydropower Assets
  (EHA)](https://hydrosource.ornl.gov/data/datasets/eha-capacity-factor-plant-database-2005-2024/)
  -- Database of \~2,300 US hydropower plants with nameplate capacity,
  operating mode, location, and capacity factors.
- [HILARRI v3](https://hydrosource.ornl.gov/data/datasets/hilarri-v3/)
  -- Hydropower Infrastructure - LAkes, Reservoirs, and Rivers database
  linking hydropower plants to dams, reservoirs, and river reaches.
  Provides GRanD IDs, NHDPlus COMIDs, and HUC codes.
- [ResOpsUS](https://doi.org/10.5281/zenodo.5367383) -- Observed
  reservoir operations (storage, inflow, outflow) for \~700 major US
  reservoirs (Steyaert et al. 2021). Time series largely cover
  1930-2020.

### Streamflow data sources

- [USGS NWIS](https://waterdata.usgs.gov/nwis) -- Daily and
  instantaneous streamflow at thousands of gauges nationwide. Accessed
  via the `dataRetrieval` R package.
- [California CDEC](https://cdec.water.ca.gov/) -- California Data
  Exchange Center providing reservoir and streamflow data. Accessed via
  the `cder` R package.
- [Reclamation RISE](https://data.usbr.gov/rise/api) -- Bureau of
  Reclamation's Information Sharing Environment. Provides daily
  flow/release data at Reclamation facilities.
- [Colorado CDSS](https://dwr.state.co.us/tools/statetype) -- Colorado's
  Decision Support Systems providing streamflow and diversion data
  across the state.
- [Reclamation Pacific Northwest
  Hydromet](https://www.usbr.gov/pn/hydromet/) -- Daily hydromet data
  for Columbia Basin facilities (Reclamation's Pacific Northwest
  Region).
- [Reclamation Missouri Basin
  Hydromet](https://www.usbr.gov/gp/hydromet/) -- Daily hydromet data
  for Missouri Basin facilities (Reclamation's Great Plains Region).
- [USACE NWD
  Dataquery](https://www.nwd-wc.usace.army.mil/dd/common/dataquery/www/)
  -- Army Corps of Engineers Northwestern Division near-real-time and
  historical data for Columbia Basin dams.

### Tools and software

- [Grid Hydro](https://data.pnl.gov/group/478/nodes/project/37909) --
  PNNL's home for hydrology and hydropower related resources, including
  data, code, software packages, models, reports and journal articles.
- [PUDL](https://catalyst.coop/pudl/) -- Public Utility Data Liberation
  project, providing cleaned and standardized EIA data as Parquet files.
- [hydrofixr](https://github.com/pnnl/hydrofixr) -- R package for
  retrieving and processing USACE hydropower dam data (used in earlier
  B1-data versions; replaced by direct NWD API calls in v1.4).

### Publications

- Turner, S.W.D., Voisin, N. & Nelson, K. (2022). Revised monthly energy
  generation estimates for 1,500 hydroelectric power plants in the
  United States. *Scientific Data* 9, 675.
  https://doi.org/10.1038/s41597-022-01748-x
- Bracken, C., Son, Y., Broman, D. et al. GODEEEP-hydro: Historical and
  projected power system ready hydropower data for the United States.
  Sci Data 12, 875 (2025). https://doi.org/10.1038/s41597-025-05097-3
- Turner, S.W.D. (2025). Monthly generation for 593 hydropower plants in
  the United States: 1980-2022. *Scientific Data*.
  https://www.nature.com/articles/s41597-025-05323-y
- Steyaert, J.C., Condon, L.E., Turner, S.W.D. & Voisin, N. (2022).
  ResOpsUS, a dataset of historical reservoir operations in the
  contiguous United States. *Scientific Data* 9, 34.
  https://doi.org/10.1038/s41597-022-01134-7

## License

BSD 2-Clause License. See [LICENSE](LICENSE) for full text.

Copyright (c) 2022, Pacific Northwest National Laboratory. All rights
reserved.

## Citation

If you use this dataset, please cite:

Turner, S.W.D., Voisin, N. & Nelson, K. (2022). Revised monthly energy
generation estimates for 1,500 hydroelectric power plants in the United
States. *Scientific Data* 9, 675.
https://doi.org/10.1038/s41597-022-01748-x

and

Bracken, C., Broman, D. & Voisin, N. (2026). RectifHyd v1.5.0: Monthly
hydropower generation estimates for 1,500 hydroelectric power plants in
the United States (2001-2025)
[DataHub](https://data.pnl.gov/group/478/nodes/dataset/38450).

## Authors

Cameron Bracken (PNNL), Daniel Broman (PNNL), Nathalie Voisin (PNNL)

## Corresponding authors

cameron.bracken@pnnl.gov, nathalie.voisin@pnnl.gov

## References

\[1\] Turner, S.W.D., Voisin, N. & Nelson, K. Revised monthly energy
generation estimates for 1,500 hydroelectric power plants in the United
States. Sci Data 9, 675 (2022).
https://doi.org/10.1038/s41597-022-01748-x

\[2\] Bracken, C., Son, Y., Broman, D. et al. GODEEEP-hydro: Historical
and projected power system ready hydropower data for the United States.
Sci Data 12, 875 (2025). https://doi.org/10.1038/s41597-025-05097-3

\[3\] Steyaert, J., Condon, L., Turner, S. & Voisin, N. (2021). ResOpsUS
\[Data set\]. Zenodo. https://doi.org/10.5281/zenodo.5367383

\[4\] U.S. Energy Information Administration. EIA-923/906/920. \[Data
set\]. EIA. https://www.eia.gov/electricity/data/eia923/ (all
spreadsheets 2001 - 2025)

\[5\] Carly H. Hansen, Paul G. Matson, Bryan B. Bozeman and Sean Turner.
2024. Hydropower Infrastructure -- LAkes, Reservoirs, and RIvers
(HILARRI), Version 3. HydroSource. Oak Ridge National Laboratory, Oak
Ridge, Tennessee, USA. DOI: 10.21951/HILARRI/2474802

\[6\] Megan M. Johnson, Shih-Chieh Kao and Rocio Uría-Martínez. 2024.
Existing Hydropower Assets (EHA) Plant Database, 2024. HydroSource. Oak
Ridge National Laboratory, Oak Ridge, Tennessee, USA. DOI:
https://doi.org/10.21951/EHA_FY2024/2344934
