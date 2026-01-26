# RectifHyd v1.4.0 – Monthly hydropower generation estimates for 1,500
hydroelectric power plants in the United States


- [RectifHyd v1.4.0 – Monthly hydropower generation estimates for 1,500](#rectifhyd-v140--monthly-hydropower-generation-estimates-for-1500)
  - [Overview](#overview)
  - [New in version v1.4.0](#new-in-version-v140)
  - [Direct data download](#direct-data-download)
  - [Using the data](#using-the-data)
  - [History](#history)
  - [Reproduce RectifHyd](#reproduce-rectifhyd)
  - [Contacts](#contacts)
  - [Related datasets and resources](#related-datasets-and-resources)
  - [References](#references)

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
2001 through the end of 2024 for about 1500 plants in the US.

## New in version v1.4.0

-   The data has been updated through the end of 2024 (previously it
    only extended through 2022)
-   The column names have been changed to all lower case
-   The code has been cleaned up and better documented
-   The data has been thoroughly QA/QC’d and several bugs from the
    previous version have been fixed
-   This release is hosted on PNNL’s DataHub but older versions will
    still be hosted on Zenodo
-   The code for this version will be archived with the DataHub release
    but the repo will not be hosted publicly

See the [History](#history) section below for the details about the
older versions.

## Direct data download

In R:

``` r
readr::read_csv("<update>") #or read.csv
```

In Python:

``` python
import pandas as pd
pd.read_csv("<update>")
```

## Using the data

The dataset is in tabular csv format with the following columns:

-   `eia_id`: Plant ID used by the Energy Information Administration.
    Note that some hydropower plants have mutiple eia_ids for reporting
    purposes, eg. Hoover Dam.
-   `eha_ptid`: Plant ID from ORNL Existing Hydropower Assets (EHA)
    database.
-   `plant`: Plant name.
-   `state`: State in which the plant is located (two letter
    abbreviation).
-   `date`: Date of the first day of the month (YYYY-MM-DD format).
-   `year`: Year of generation.
-   `month`: Month of generation.
-   `monthi`: Numeric month index (1-12).
-   `nameplate_mw`: Nameplate capacity of the plant in megawatts.
-   `eia_fraction`: Disaggregation fraction (a.k.a. proportion or
    weight) computed based on EIA data for annual to monthly
    disaggregation.
-   `eia_mwh`: Monthly net energy estimate from EIA-923. A small number
    of these values are imputed for comparison purposes.
-   `eia_monthly_imputed`: Flag indicating that a monthly data value was
    imputed and was originally missing from the EIA 923 data or
    determined to be erroneous during the QA/QC process. Imputation of
    monthly EIA generation values was introduced in version 1.3.
-   `eia_obs_freq`: Denotes the observation frequency noted in EIA-923
    data, “A”=Annual, “M”=Monthly, “NA”=Missing information, “AM” or
    “AM/A”=Mixed Annual and Monthly for different reported data.
-   `rectifhyd_fraction`: Updated disaggregation fraction for annual to
    monthly generation.
-   `rectifhyd_mwh`: “RectifHyd” monthly net energy estimate.
-   `rectifhyd_method`: Denotes data used to disaggregate annual
    generation (e.g., total_plant_outflow, turbine_release, huc4_flow).
-   `smoothed`: Flag indicating that a monthly disaggregation fractions
    for the year were smoothed during the QA/QC process. Smoothing is
    applied if any monthly generation exceeds the nameplate capacity of
    a plant or if it exceeds 25% of the annual generation.
-   `scaled`: Flag indicating that a monthly disaggregation fractions
    were scaled during the QA/QC process. Scaling is applied only when
    smoothing is not sufficient to ensure nameplate capacity of a plant
    is not exceeded or if it exceeds 25% of the annual generation after
    smoothing. Scaling preserves the monthly generation shape but does
    not exceed nameplate capacity. Introduced in version 1.3.0.
-   `use_eia_monthly`: Flag indicating whether to use the original EIA
    monthly data instead of RectifHyd in tha case that reliable monthly
    generation data is available.
-   `recommended_data`: The recomendded data source to use, either
    “rectifhyd” or “eia” for specific plant/year.
-   `n_hours`: Number of hours in the month.
-   `recommended_mwh`: The recommended monthly generation value based on
    the recommended_data column.

## History

The original RectifHyd disaggregation procedure was conceived by
Nathalie Voisin and implemented by Sean Turner (now at ORNL) around 2022
at PNNL and a \[journal paper\][1] detailing the 1.0.0 release, the
methodology, validation and dataset structure was published in 2023.
Since then the dataset and codebase has been updated and maintained by
Cameron Bracken with additions by Daniel Broman. The versions and their
features are detailed in the table below.

<table>
<colgroup>
<col style="width: 20%" />
<col style="width: 20%" />
<col style="width: 20%" />
<col style="width: 20%" />
<col style="width: 20%" />
</colgroup>
<thead>
<tr>
<th>Version</th>
<th>Release date</th>
<th>Time coverage</th>
<th>Disaggregation proxies</th>
<th>Notes</th>
</tr>
</thead>
<tbody>
<tr>
<td><a href="link%20to%20datahub">1.4.0</a></td>
<td>Jan 2026</td>
<td>2001-2024</td>
<td>Turbine release, total outflow, representative gage data, ResOps,
HUC4 gage flow</td>
<td>Extended to 2024, lowercase column names, code cleanup</td>
</tr>
<tr>
<td><a href="https://zenodo.org/records/11584567">1.3.0</a></td>
<td>Jun 2024</td>
<td>2001-2022</td>
<td>Turbine release, total outflow, representative gage data, ResOps,
HUC4 gage flow</td>
<td>Expanded sources of proxy flow data and improved handling of missing
and bad data</td>
</tr>
<tr>
<td><a href="https://zenodo.org/records/10011017">1.2.1</a></td>
<td>Oct 2023</td>
<td>2001-2022</td>
<td>ResOps, HUC4 gage flow</td>
<td>Bug fix release</td>
</tr>
<tr>
<td><a href="https://zenodo.org/records/8422075">1.2.0</a></td>
<td>Oct 2023</td>
<td>2001-2022</td>
<td>ResOps, HUC4 gage flow</td>
<td>Extended dataset to 2022</td>
</tr>
<tr>
<td>1.1.0</td>
<td></td>
<td>2001-2020</td>
<td>ResOps, HUC4 gage flow</td>
<td>1.1.0 was not publicly released</td>
</tr>
<tr>
<td><a href="https://zenodo.org/records/6975363">1.0.1</a></td>
<td>Aug 2022</td>
<td>2001-2020</td>
<td>ResOps, HUC4 gage flow</td>
<td>Bug fix release</td>
</tr>
<tr>
<td><a href="https://zenodo.org/records/6607825">1.0.0</a></td>
<td>Jun 2022</td>
<td>2001-2020</td>
<td>ResOps, HUC4 gage flow</td>
<td>Initial release</td>
</tr>
</tbody>
</table>

![](plots/data_source_comparison.png)

## Reproduce RectifHyd

RectifHyd relies on a number of open and/or publicly available datasets.
The steps for reproducing the dataset from scratch are detailed below.
Although we would recommend starting from the [input data
archive](link%20to%20zenodo).

1.  Clone this repo to get all scripts.
2.  Download the [input data as a
    bundle](link%20needed%20from%20datahub) for simplcity or
    alternatively download each of the following datasets and place them
    in the `data` directory:

-   [ResOpsUS](https://doi.org/10.5281/zenodo.5367383)[2]
-   [EIA-923](https://www.eia.gov/electricity/data/eia923/)[3] (all
    spreadsheets 2001 - 2024)
-   [HILARRI
    v3](https://hydrosource.ornl.gov/data/datasets/hilarri-v3/)[4]
-   [Existing Hydropower Assets (EHA)
    2023](https://doi.org/10.21951/EHA_FY2023/1972057)[5]

1.  Run the following R scripts in the main directory to re-create this
    dataset:

<table>
<colgroup>
<col style="width: 17%" />
<col style="width: 82%" />
</colgroup>
<thead>
<tr>
<th>Script Name</th>
<th>Description</th>
</tr>
</thead>
<tbody>
<tr>
<td><code>1a_process_eia_spreadsheets.R</code></td>
<td>Process EIA-923 data releases (2001-2024), extract hydropower net
generation, output clean data as .csv</td>
</tr>
<tr>
<td><code>1b_download_gauge_flow.R</code></td>
<td>Download daily streamflow and reservoir release data from multiple
sources (USGS, CDEC, etc.)</td>
</tr>
<tr>
<td><code>2a_disaggregate_using_release.R</code></td>
<td>Compute monthly fractions using reservoir releases from ResOpsUS and
gauge-based turbine flow</td>
</tr>
<tr>
<td><code>2b_disaggregate_using_usgs.R</code></td>
<td>Compute monthly disaggregation fractions using HUC4 representative
downstream flows</td>
</tr>
<tr>
<td><code>3_combine_and_compute_monthly_generation.R</code></td>
<td>Combine flow-based disaggregation fractions and perform
disaggregation of annual to monthly generation</td>
</tr>
<tr>
<td><code>4_create_final_file.R</code></td>
<td>Clean up and prepare the final versioned RectifHyd file</td>
</tr>
</tbody>
</table>

## Contacts

For questions about the datasets please feel free to contact us:

Version 1.1 through 1.4 - cameron.bracken@pnnl.gov,
nathalie.voisin@pnnl.gov

Version 1.0, 1.0.1 - sean.turner@ornl.gov, nathalie.voisin@pnnl.gov

## Related datasets and resources

-   [Grid Hydro](link) - PNNL’s home for hydrology and hydropower
    related resources, including data, code, software packages, models,
    reports and journal articles.
-   [B1-data](https://github.com/HydroWIRES-PNNL/B1-data) - An expansion
    of the RectifHyd dataset that includes weekly generation estimates
    as well as power generation constraints (min, max, ramping) that is
    intended for use in grid models such as Production Cost Models
    (PCMs).
-   [RectifHydPlus](https://hydrosource.ornl.gov/data/datasets/rectifhydplus_v1-1/) -
    An alternative dataset created by Sean Turner at ORNL providing
    monthly hydropower for 593 plants with nameplate capacity \> 10MW,
    including additional years of monthly data (1980 - 2019) and an
    additional source of generation data.

## References

[1] Turner, S.W.D., Voisin, N. & Nelson, K. Revised monthly energy
generation estimates for 1,500 hydroelectric power plants in the United
States. Sci Data 9, 675 (2022).
[](https://doi.org/10.1038/s41597-022-01748-x)

[2] Steyaert, J., Condon, L., Turner, S. & Voisin, N. (2021). ResOpsUS
\[Data set\]. Zenodo. [](https://doi.org/10.5281/zenodo.5367383)

[3] U.S. Energy Information Administration. EIA-923/906/920. \[Data
set\]. EIA. [](https://www.eia.gov/electricity/data/eia923/) (all
spreadsheets 2001 - 2024)

[4] Hansen, C.H., et al. Hydropower Infrastructure - LAkes, Reservoirs,
and Rivers (HILARRI) v3. DOI: 10.21951/HILARRI/1781642
(https://hydrosource.ornl.gov/data/datasets/hilarri-v3/)

[5] Megan M. Johnson, Shih-Chieh Kao, and Rocio Uria-Martinez. 2023.
Existing Hydropower Assets, 2023. HydroSource. Oak Ridge National
Laboratory, Oak Ridge, Tennessee, USA.
[](https://doi.org/10.21951/EHA_FY2023/1972057)
