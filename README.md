# tidyschoolvax

An R package to standardize and combine school-level vaccination data for the United States. The project aims to assess age-specific susceptibility and clustering in non-vaccinated populations at the county and school district levels, supporting public health preparedness and outbreak response efforts.

## Project Overview

tidyschoolvax processes and analyzes vaccination coverage data from multiple U.S. states to create standardized immunity profiles. The project is particularly focused on measles vaccination coverage using MMR (Measles, Mumps, and Rubella) vaccine data from kindergarten enrollment records.

## Installation

Install the development version from GitHub:

```r
# Install remotes if not already installed
install.packages("remotes")

# Install tidyschoolvax from GitHub
remotes::install_github("ACCIDDA/tidyschoolvax")
```

Alternatively, using `devtools`:

```r
install.packages("devtools")
devtools::install_github("ACCIDDA/tidyschoolvax")
```

To install with vignettes built:

```r
remotes::install_github("ACCIDDA/tidyschoolvax", build_vignettes = TRUE)
```

## Environment Setup

The geocoding and school status lookup steps require a Google Maps API key with the Geocoding API and Places API enabled. Set your key in your R session or `.Renviron` file before running the preprocessing pipeline:

```r
# Set for the current session
Sys.setenv(GOOGLEGEO_API_KEY = "YOUR_GOOGLE_API_KEY")

# Or add to ~/.Renviron (persistent across sessions):
# GOOGLEGEO_API_KEY=YOUR_GOOGLE_API_KEY
```

Never hard-code API keys in scripts or commit them to version control.

## Vignettes

The package includes a vignette that walks through the complete preprocessing pipeline from data download through geocoding:

```r
# List available vignettes
vignette(package = "tidyschoolvax")

# Open the preprocessing orchestration vignette
vignette("preprocessing-orchestration", package = "tidyschoolvax")
```

The vignette covers:

1. **Configuration** – specifying state, vaccine type, and API key
2. **Agnostic data download** – GreatSchools.org and CDC VaxView data
3. **State-specific download** – kindergarten vaccination and DOE/DOA school data
4. **School standardization** – name matching, unique ID assignment, and geocoding
5. **State-specific cleaning** – applying state-level data cleaning rules
6. **Final formatting and DQA** – formatting, data quality checks, and output generation

## Quick Start

```r
library(tidyschoolvax)

# 1. Set up directory paths for a state
paths <- setup_paths(project_root = here::here(), state = "ca")
list2env(paths, envir = environment())

# 2. Download state-agnostic data (GreatSchools.org, CDC VaxView)
download_agnostic_data(
  state            = "ca",
  state_name       = "California",
  greatschools_dir = temp_data_dir,   # the scraped table is written to processed/
  vaxview_dir      = vaxview_dir
)

# 3. Standardize school names, assign unique IDs, and geocode
school_vax_joined <- standardize_schools(
  state_id         = "ca",
  temp_data_dir    = temp_data_dir,   # the parsed tables are read from here
  review_dir       = review_dir,      # unmatched_school_review.csv goes here
  state_geo_dir    = state_geo_dir,
  state_dir        = state_dir,
  addr_source_pref = "kinder"
)

# 4. Apply final formatting and DQA checks
run_final_formatting(
  state                = "ca",
  vaccine_type_to_keep = "mmr",
  temp_data_dir        = temp_data_dir,
  clean_data_dir       = clean_data_dir,
  vaxview_dir          = vaxview_dir,
  general_data_dir     = general_data_dir,
  state_dir            = state_dir,
  outputs_data_dir     = outputs_data_dir,
  review_dir           = review_dir,  # data-quality flag files
  series_subfolder     = TRUE         # one output folder per series
)
```

`vaccine_type_to_keep` also takes several types (e.g. `c("mmr", "all_required")`) or `NULL` for
every type in the data. Each is then formatted separately into its own subfolder (the series are
never merged, since duplicate removal and the DQA checks assume one series), and a stacked,
labelled `cleaned_data_all_types.csv` is written to `clean_data_dir`. VaxView, which is MMR-only,
is added only to series named `mmr*` unless `include_vaxview` says otherwise.

Alongside `cleaned_data`, `run_final_formatting()` saves the excluded rows (every row left out, with an
`exclusion_reason` and its original values) and `cleaned_data_years_by_school` (one row per school and
vaccine type, a column per year, flags for duplicate and missing years; also available as
`summarise_years_by_school()`). With several types or `series_subfolder = TRUE`, as above, both are
written at the top of `clean_data_dir`, the first as `cleaned_data_excluded_rows_all_types`. A single
type without `series_subfolder` writes `cleaned_data_excluded_rows` beside `cleaned_data`.

See `vignette("preprocessing-orchestration", package = "tidyschoolvax")` for a complete, annotated walkthrough.

## Key Functions

### Path Setup

| Function | Description |
|---|---|
| `setup_paths()` | Build the standard directory tree for a given state |

### Data Download

| Function | Description |
|---|---|
| `download_agnostic_data()` | Download GreatSchools.org and CDC VaxView data |
| `scrape_greatschools_schools()` | Scrape school listings from GreatSchools.org |
| `combine_vaxview_data()` / `save_vaxview_parquet()` | Load and save CDC VaxView data |

### Preprocessing and Standardization

| Function | Description |
|---|---|
| `standardize_schools()` | Match school names across sources, assign IDs, and geocode |
| `review_unmatched_schools()` | List the closest reference candidates for kindergarten schools that matched nothing, with a likely explanation (also written by `standardize_schools()` as `unmatched_school_review.csv`) |
| `clean_kinder_data()` | Clean and standardize kindergarten vaccination data |
| `clean_doe_data()` | Clean Department of Education school roster data |
| `clean_greatschools_data()` | Clean GreatSchools.org data |
| `standardize_kinder_format()` | Standardize column formats for kindergarten data |
| `run_final_formatting()` | Apply final formatting rules and DQA checks |
| `estimate_api_cost()` | Estimate a run's Google API requests and cost beforehand by running `standardize_schools()` in dry-run mode (nothing is sent or cached); the actual cost of a run is logged to `api_logs/` |

### Data Quality Assurance (DQA)

| Function | Description |
|---|---|
| `run_dqa_checks()` | Run all DQA checks and return a summary and detailed results |
| `check_duplicates()` | Identify duplicate school-year records |
| `check_negative_values()` | Find records with negative values |
| `check_exceeding_enrollment_values()` | Find counts that exceed enrollment |
| `check_coverage_outliers()` | Detect unrealistic coverage percentages |
| `check_enrollment_deviation()` | Flag unusual year-over-year enrollment changes |
| `check_vaccination_deviation()` | Flag unusual year-over-year vaccination count changes |
| `check_extreme_outliers()` | Identify likely data entry errors |
| `generate_dqa_summary()` | Write a summary CSV of DQA results |
| `generate_detailed_dqa_report()` | Write per-check detail files of flagged records |

### Utilities

| Function | Description |
|---|---|
| `clean_state_data()` | Format raw state data to standardized column requirements |
| `standardized_school_name()` / `standardized_county_name()` | Normalize name strings |
| `match_locations()` | Match schools across data sources by string distance |
| `get_geo_info()` | Geocode addresses via the Google Geocoding API |
| `check_expected_files()` | Verify that expected output files exist after each step |
| `create_state_download_script()` | Scaffold a new state-specific download script |

## Project File Structure

`setup_paths(project_root, state)` builds this layout in the project that runs the pipeline.
`T` is tracked in git, `I` is ignored.

```
data_processing/                     intermediate data only
├── shared/vaxview/                  national VaxView, one copy for all states
└── <st>/
    ├── raw/                      I  files as received
    │   ├── <source>/                e.g. kindergarten_immunity/, kg_enrollment/
    │   └── manual/               T  hand-obtained inputs
    ├── processed/                I  everything the pipeline makes
    │     kinder_dat, doe_dat, greatschools_dat          .parquet
    │     kinder_vaccination_clean_02, _03               .parquet
    │     other_dat (optional third source)              .csv or .xlsx
    │     nces_reference_<st>.rds
    │     step reports                                   .csv
    └── geocoding/                T  geocoded_cache.parquet, status_cache.parquet

source/tidyschoolvax/<st>/        T  01_download.R, 03_state_cleaning.R, runner .Rmd

output/tidyschoolvax/<st>/        T  final outputs
├── <series>/                        e.g. mmr/, all_required/
│     cleaned_data.csv
│     obs, locations, obs_populations, linkage_key       .parquet
├── cleaned_data_all_types.csv                    states with 2+ series
├── cleaned_data_excluded_rows_all_types.csv
└── cleaned_data_years_by_school.csv

checks/tidyschoolvax/
├── <st>/<series>/                T  data-quality flags (.csv)
├── <st>/unmatched_school_review.csv
└── api_logs/                     T  Google API call logs
```

- **Rule of thumb:** `raw/` is what was received, `processed/` is what the pipeline made.
  `01_download.R` reads `raw/`; later steps read `processed/`, `geocoding/`, `raw/manual/` and
  `shared/`.
- **Source folders:** `setup_paths()` does not create `raw/<source>/`. Each `01_download.R` creates
  the ones its state uses and puts the files directly in them.
- **One series:** with `series_subfolder = TRUE`, a single series still writes the excluded-rows
  and years-by-school tables at the top of the state's output folder; only
  `cleaned_data_all_types.csv` needs two or more.
- **Formats:** Parquet for intermediates, model inputs and the geocoding caches; CSV for final tables
  and anything a person opens; RDS only for the NCES reference.
- **Interrupted geocoding:** `geocoding_progress.parquet` stays in `geocoding/` until a run finishes.
- **Model:** `imugap` keeps its own `source/imugap/<st>/`, `output/imugap/<st>/` and
  `checks/imugap/`; this package does not write them.

## Repository Structure

```
tidyschoolvax/
├── R/                      # Package source functions
├── src/                    # C++ (school-name matching)
├── man/                    # Function documentation
├── inst/templates/         # State-specific script templates and orchestration vignette
├── tests/                  # Unit tests (testthat)
├── data/                   # Reference data (ZIP/county, VaxView)
├── docs/                   # Architecture and workflow notes
├── DESCRIPTION
└── NAMESPACE
```

## Data Sources

The package currently supports preprocessing of vaccination coverage data from:

- **California** (CA)
- **Maryland** (MD)
- **North Carolina** (NC) – in development

Data includes:
- Kindergarten MMR vaccine coverage by school year
- School-level and county-level aggregations
- GreatSchools.org school reference data
- CDC VaxView national vaccination coverage data

## Project Context

This work supports efforts from the International Vaccine Access Center (IVAC) at Johns Hopkins University and the Atlantic Coast Center for Infectious Disease Dynamics and Analytics (ACCIDDA) in infectious disease outbreak preparedness, particularly for measles. The project aims to provide rapid assessment capabilities for:

- Age-specific susceptibility by school, county, state
- Clustering in non-vaccinated populations
- School catchment area analysis
- Support for outbreak response modeling

## License

MIT License:

Copyright (c) tidyschoolvax contributors

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.

## Contributing

[Bug reports](https://github.com/ACCIDDA/tidyschoolvax/issues) and [pull requests](https://github.com/ACCIDDA/tidyschoolvax/pulls) are welcome on GitHub.

## Contact

For questions or contributions, please contact the ACCIDDA team or open an issue on GitHub.
