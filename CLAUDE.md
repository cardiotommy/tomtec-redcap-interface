# CLAUDE.md — TomTec REDCap Interface

This file provides guidance for AI assistants working in this repository.

## Project Overview

This is a small R-based **ETL (Extract-Transform-Load) pipeline** for medical research. It reads echocardiography data exported from **TomTec** ultrasound analysis software, transforms it into a REDCap-compatible format, and uploads it to a **REDCap** clinical research database at UNSW.

**Domain context:**
- **TomTec** — cardiac imaging software that analyses echocardiograms (ultrasound of the heart) and exports measurements as CSV/TXT files.
- **REDCap** — Research Electronic Data Capture; a secure web platform for clinical data collection.
- **TTE** — Transthoracic Echocardiogram; the study type being processed.
- **GLS** — Global Longitudinal Strain; a key cardiac function metric derived from the echo.

## Repository Structure

```
tomtec-redcap-interface/
├── CLAUDE.md               # This file
├── README.md               # Minimal project title only
├── LICENSE                 # GNU GPL v3
├── .gitignore              # R-standard gitignore
├── .lintr                  # lintr linting configuration
├── .Renviron.example       # Template for local credentials (copy to .Renviron)
├── main.R                  # Pipeline entry point — run this to execute the full pipeline
├── requisites.R            # Step 1: Load packages and pull REDCap data
├── worksheet_compiler.R    # Step 2: Parse TomTec CSVs and format for REDCap
└── redcap-push.R           # Step 3: Analyse strain data and write back to REDCap
```

There are **no subdirectories**, no test suite, and no CI/CD.

## Script Roles (Pipeline Order)

### 0. `main.R` — Pipeline Entry Point

The single script to run for a complete import. It:

1. Sources `requisites.R` (loads packages, credentials, pulls REDCap data).
2. Resolves the TomTec export directory from the `TOMTEC_PATH` env var or the first command-line argument.
3. Validates the path exists and is non-empty.
4. Sources `worksheet_compiler.R` and calls `combine_worksheets()`.
5. Validates that the result contains at least one record.
6. Calls `redcap_write()` to upload the compiled worksheets.
7. Sources `redcap-push.R` to run the pre/post-op strain analysis and write status flags.

**Usage:**
```r
# In an R session (reads TOMTEC_PATH from .Renviron):
source("main.R")

# From the command line:
Rscript main.R /path/to/tomtec/exports
```

### 1. `requisites.R` — Setup and Data Retrieval

Loads all R package dependencies and fetches the full REDCap dataset:

```r
library(tidyverse)
library(readxl)
library(vroom)
library(janitor)
library(REDCapR)
```

Establishes the REDCap connection variables (`uri`, `token`, `id_token`) and populates `redcap_data` via `redcap_read()` with batching (100 records per batch, 0.5 s inter-batch delay).

**Run this first** before any other script. Its output (`redcap_data`, `uri`, `token`) is consumed by the downstream scripts.

### 2. `worksheet_compiler.R` — TomTec CSV Parser

Defines `combine_worksheets(path)` (called by `main.R`), which:

1. Reads all `*.txt` files in the chosen directory (TomTec exports tab/comma-delimited files with a `.txt` extension).
2. Skips the first 6 header rows of each file.
3. Selects `FindingId`, `ValueToUse`, and `Label` columns.
4. Pivots from long to wide format (one row per study × date combination).
5. Extracts `study_id` and `tte_date` from filenames (format: `<study_id>-<DD-MMM-YYYY>...`).
6. Drops non-cardiac-adult measurement prefixes (`us.ped`, `us.ca.stress`, `us.ob`, `us.ca.gv`).
7. Renames TomTec internal field codes to REDCap instrument field names (e.g., `lv_ivsd_bmode` → `tte_ivs`).
8. Assigns `redcap_repeat_instance` per patient (ordered by date ascending).
9. Applies the unit correction `tte_lateraleprime / 100` (converts cm/s from mm/s).
10. Adds required REDCap metadata columns: `redcap_repeat_instrument = "tte_data"`, `tte_data_complete = "2"`.

The resulting `worksheets` data frame is returned to `main.R`, which validates it and calls `redcap_write()`.

### 3. `redcap-push.R` — Strain Analysis and REDCap Write-Back

Processes the REDCap `tte_data` instrument to identify pre- and post-operative LV GLS measurements:

- Filters for complete TTE records (`tte_data_complete == 2`).
- Labels records as `"pre"` (sequence ≤ 1) or `"post"` (sequence = 2) based on `tte_seq`.
- Selects the **most recent pre-op** echo with GLS per patient (`slice_max` on date).
- Selects the **earliest post-op** echo with GLS per patient (`slice_min` on date).
- Joins pre and post into `paired_strain_data`.
- Writes status flags back to REDCap: `pre_tte_status = 4` and `post_tte_status = 4`.

## R Package Dependencies

| Package    | Purpose                                      |
|------------|----------------------------------------------|
| tidyverse  | Core data manipulation (dplyr, tidyr, etc.)  |
| readxl     | Reading Excel files (imported, not directly used in current scripts) |
| vroom      | Fast multi-file CSV reading                  |
| janitor    | `clean_names()` to normalise column names    |
| REDCapR    | REDCap API client (`redcap_read`, `redcap_write`) |

Install all dependencies with:
```r
install.packages(c("tidyverse", "readxl", "vroom", "janitor", "REDCapR"))
```

## REDCap Data Model

The pipeline works with the `tte_data` **repeating instrument** in REDCap. Key fields:

| REDCap Field            | Source / Meaning                                      |
|-------------------------|-------------------------------------------------------|
| `study_id`              | Patient identifier (from filename)                    |
| `tte_date`              | Echo date (from filename, parsed as `dmy()`)          |
| `redcap_repeat_instrument` | Always `"tte_data"`                              |
| `redcap_repeat_instance`   | Sequential echo number per patient (1, 2, …)    |
| `tte_seq`               | Sequence flag: 1 = pre-op, 2 = post-op               |
| `tte_data_complete`     | REDCap completion status: 2 = complete                |
| `tte_ivs`               | Interventricular septum thickness (B-mode)            |
| `tte_lvedd`             | LV end-diastolic diameter                             |
| `tte_lvglsaverage`      | LV global longitudinal strain (average)               |
| `tte_lvglsa4c/a2c/a3c`  | Per-view LV GLS measurements                         |
| `pre_tte_status` / `post_tte_status` | Status flags written back after processing |

## Coding Conventions

This codebase uses **tidyverse style throughout**:

- Use the pipe operator `%>%` (magrittr; not the native `|>` pipe).
- Prefer `dplyr` verbs: `filter()`, `select()`, `mutate()`, `group_by()`, `rename()`, `slice_max()`, `slice_min()`.
- Use `pivot_wider()` / `pivot_longer()` for reshaping (not `spread()`/`gather()`).
- Column name normalisation with `janitor::clean_names()`.
- Date parsing with `lubridate::dmy()`.
- NA handling: always use explicit `!is.na()` checks before GLS comparisons.
- `case_when()` for multi-branch conditional logic.

**REDCapR write calls** always use:
```r
redcap_write(
  interbatch_delay = 0.5,
  continue_on_error = FALSE,
  overwrite_with_blanks = FALSE,
  convert_logical_to_integer = FALSE,
  verbose = TRUE,
  config_options = NULL
)
```

Do not change `continue_on_error` to `TRUE` — failures should halt the pipeline to prevent partial writes.

## Security Warning — Credentials

**Do not commit real credentials to version control.** `requisites.R` loads tokens from environment variables; the `.Renviron` file (already covered by `.gitignore`) is the correct place to store them:

```r
# In .Renviron (gitignored):
REDCAP_TOKEN=your_token_here
REDCAP_ID_TOKEN=your_id_token_here

# In requisites.R:
token    <- Sys.getenv("REDCAP_TOKEN")
id_token <- Sys.getenv("REDCAP_ID_TOKEN")
```

Do not add `.Renviron` credential files or any file containing tokens to commits.

A `.Renviron.example` template is provided. To set up credentials locally:
```bash
cp .Renviron.example .Renviron
# edit .Renviron with your actual tokens, then restart R
```

## Running the Pipeline

> **Prerequisites:** R ≥ 4.1, all packages installed, access to the UNSW REDCap instance and the TomTec export directory.

**First-time setup:**
```bash
cp .Renviron.example .Renviron
# Fill in REDCAP_TOKEN, REDCAP_ID_TOKEN, and TOMTEC_PATH, then restart R
```

**Full import (interactive R session):**
```r
source("main.R")
```

**Full import (command line):**
```bash
Rscript main.R /path/to/tomtec/exports
```

The pipeline halts with a clear error message if credentials are missing, the directory is invalid, or no records are found.

## Linting

A `.lintr` file is included. Run linting from an R session with:
```r
install.packages("lintr")   # if not already installed
lintr::lint_dir(".")
```

Enforced rules: line length ≤ 120 characters, `snake_case` object names, `<-` assignment operator.

## What This Project Does NOT Have

- **Tests** — no unit or integration tests exist.
- **CI/CD** — no GitHub Actions or other automation.
- **Docker** — no containerisation.

When adding features, keep the same minimalist structure. Introduce new scripts only when there is a clearly distinct processing step.

## TomTec Field Name Reference

The full mapping from TomTec internal codes to REDCap field names (from `worksheet_compiler.R`):

| TomTec Field (after `clean_names` + prefix strip) | REDCap Field        | Measurement                            |
|----------------------------------------------------|---------------------|----------------------------------------|
| `lv_ivsd_bmode`                                    | `tte_ivs`           | IVS thickness                          |
| `lv_minaxd_bmode`                                  | `tte_lvedd`         | LV end-diastolic diameter              |
| `lv_pwd_bmode`                                     | `tte_pw`            | Posterior wall thickness               |
| `lv_minaxs_bmode`                                  | `tte_lvesd`         | LV end-systolic diameter               |
| `lv_edv_bp_bmode`                                  | `tte_lvedv`         | LV end-diastolic volume                |
| `lv_esv_bp_bmode`                                  | `tte_lvesv`         | LV end-systolic volume                 |
| `lv_ef_bp_bmode`                                   | `tte_lvefbp`        | LV ejection fraction (biplane)         |
| `ao_diam_sv_bmode`                                 | `tte_aosv`          | Aortic sinus of Valsalva diameter      |
| `ao_diam_stj_bmode`                                | `tte_aostj`         | Sinotubular junction diameter          |
| `lvot_diam_bmode`                                  | `tte_lvot`          | LVOT diameter                          |
| `lvot_sv_dp_vol_flow`                              | `tte_sv`            | Stroke volume                          |
| `av_hr`                                            | `tte_hr`            | Heart rate                             |
| `la_voles_bp_bmode`                                | `tte_lavol`         | LA volume (biplane)                    |
| `ra_voles_sp_bmode_a4c`                            | `tte_ravol`         | RA volume (A4C)                        |
| `lvot_vti_antflow_doppler`                         | `tte_lvotvti`       | LVOT VTI                               |
| `lvot_vmax_antflow_doppler`                        | `tte_lvotvmax`      | LVOT Vmax                              |
| `av_vti_antflow_doppler`                           | `tte_avvti`         | AV VTI                                 |
| `av_vmax_antflow_doppler`                          | `tte_avvmax`        | AV Vmax                                |
| `av_vmean_antflow_doppler`                         | `tte_avvmean`       | AV mean velocity                       |
| `av_pgmax_antflow_doppler`                         | `tte_avpgmax`       | AV peak gradient                       |
| `av_pgmean_antflow_doppler`                        | `tte_avpgmean`      | AV mean gradient                       |
| `av_et_doppler`                                    | `tte_avet`          | AV ejection time                       |
| `av_ava_cont_vti_antflow_doppler`                  | `tte_avavti`        | AVA by continuity (VTI method)         |
| `mv_vmax_e_antflow_doppler`                        | `tte_mvewave`       | MV E-wave velocity                     |
| `mv_vmax_a_antflow_doppler`                        | `tte_mvawave`       | MV A-wave velocity                     |
| `lvdti_ea_dti_lateral`                             | `tte_lateraleprime` | Lateral e' (DTI); divided by 100       |
| `tv_vmax_regflow_doppler`                          | `tte_tvvmax`        | TV regurgitant jet Vmax                |
| `tv_pgmax_regflow_doppler`                         | `tte_pasp`          | PASP (from TV gradient)                |
| `rv_tapse_mmode`                                   | `tte_tapse`         | TAPSE (RV function)                    |
| `lv_gpls_endo_strain_tp_a4c`                       | `tte_lvglsa4c`      | LV GLS A4C view                        |
| `lv_gpls_endo_strain_tp_a2c`                       | `tte_lvglsa2c`      | LV GLS A2C view                        |
| `lv_gpls_endo_strain_tp_a3c`                       | `tte_lvglsa3c`      | LV GLS A3C view                        |
| `lv_gpls_endo_strain_tp`                           | `tte_lvglsaverage`  | LV GLS average (3-view)                |
| `la_lasred_strain_tp_a4c`                          | `tte_lasred`        | LA reservoir strain                    |
| `la_lascded_strain_tp_a4c`                         | `tte_lascded`       | LA conduit strain                      |
| `la_lascted_strain_tp_a4c`                         | `tte_lascted`       | LA contractile strain                  |
| `rv_rvfwsl_strain_tp_a4c`                          | `tte_rvglsfreewall` | RV free wall strain                    |
| `rv_rv4csl_strain_tp_a4c`                          | `tte_rvglsa4c`      | RV 4-chamber strain                    |
| `rvdti_sa_dti_lateral`                             | `tte_rvsprime`      | RV S' (DTI lateral)                    |
