# General Factsheet — SCOPE agrifood systems country factsheets

This project builds the **General Factsheet**: one HTML agrifood systems factsheet for each FAO member nation, made automatically from the data of the **AFS Data Platform** (AFS DP) with R and Quarto.

It is written for the people who maintain the factsheet and for AI assistants that work on the code. Read this page first; it says where everything is and why.

---

## Background: where the General Factsheet comes from

1. **The SCOPE Chile factsheet.** The design starts from a hand-made publication, the *SCOPE agrifood systems country factsheet: Chile* (v2, 9 September 2026), kept in `input/tmp/SCOPE_AFS_Factsheet_Chile _v2_publication_09_09_26 5.html`. Its A4 page layout, styles and icons are the basis of the report template.
2. **One generic template for every country.** The aim of this project is to turn that one-country publication into a **general** template: the same pages for every country, filled only with data from the AFS Data Platform, so that any country can be rendered without hand work. Where the platform has no data for a block, the page says so ("No data available") instead of leaving it out.
3. **Design by outcome.** The content follows the outcomes of the AFS indicator framework. For each outcome there is a design mockup (HTML, drawn for Chile) and a design and rules specification (PDF), in `input/template/`:

   | Outcome | Mockup | Specification |
   |---|---|---|
   | 1. Pre- and post-production | `General_Outcome1_ASM_14_24_26.html` | `2_Outcome1_target_design_and_spec.pdf` |
   | 2. Food, nutrition and health | `General_Outcome2_12_14_26_ASM.html` | `2_Outcome2_target_design_and_spec.pdf` |
   | 3. Environment and natural resources | `General_Outcome3_ASM_12_15_26.html` | `2_Outcome3_target_design_and_spec.pdf` |
   | 4. Livelihoods, poverty and inequality | `General_Outcome4_ASM_12_15_26.html` | `2_Outcome4_target_design_and_spec.pdf` |
   | Cross-cutting (socio-economic profile, resilience, means of implementation) | `General_CrossCutting_ASM_12_15_26.html` | `2_CrossCutting_target_design_and_spec.pdf` |

   Also in `input/template/`: the requested changes by outcome (`Modification_by_outcome_*.xlsx`), the notes for the annex (`Notes_for_annex_*.docx`) and the 2030 targets and benchmarks (`TableA1_benchmarks_update_11_25_26.xlsx`). The date in each file name is its version; the latest one is the one in force.
4. **Built on the AFS DP template.** The code started from the AFS DP data specialist template (download, extract, analyse in R). Its guide to the data is kept in [doc/AFSDP_data_guide.md](doc/AFSDP_data_guide.md).

**Status (December 2026).** All pages (Outcomes 1 to 4 and the cross-cutting page) follow their updated designs of December 2026.

---

## What the project produces

| Output | Where | What |
|---|---|---|
| Factsheets | `output/general_factsheet_report/<iso3c>.html` | One self-contained HTML page set per country, e.g. `CHL.html` |
| Render log | `output/general_factsheet_report/render_log.csv` | One row per country: rendered or failed, and why |
| Factsheet data | `data/2_processed/db-general_factsheet-countries.rds` | Every block of every country, computed and formatted |
| Status overview | `data/2_processed/status_overview.csv` | One row per country and block: status, latest year, note. Use it to see which blocks have data where. |

Under each block the page names its source (short name from `input/factsheet_sources.csv`) and links to the indicator on the AFS Data Platform; the full references are in the footer.

---

## Quick start

Requirements: R 4.6 or later with `tidyverse`, `arrow`, `httr2`, `cli`, `here`, `quarto` (and `jsonlite`), and [Quarto](https://quarto.org) installed.

1. Open **`afsdp-factsheet-general.Rproj`** in RStudio (all paths are relative to the project folder).
2. First time, or for new data: run Step 1 by hand in `main.R` (it is inside `if (FALSE)`).
3. Source `main.R` (`Ctrl` + `Shift` + `S`). It runs Steps 2 to 4.

To render only some countries, set `countries` at the top of `R/3-Render-report.R` (for example `c("CHL", "CHN")`; `NULL` = all).

To test the page of one outcome, set `test_outcome` in `R/3-Render-report.R` (for example `4`). The script then picks the test countries from `data/2_processed/status_overview.csv`: CHL (the country of the designs), the countries with the most and the least data in that outcome, and for each section a country that has no data in the whole section. They are rendered with the status badges to `output/outcome<N>_test/`, with `test_countries.csv` saying why each country was chosen.

To render one country by hand:

```sh
quarto render report/template/general_factsheet/general_factsheet_report.qmd -P iso3c:CHL
```

---

## The pipeline

```
AFS Data Platform (public links)
        │  Step 1  R/0-Download_DB.R
        ▼
data/0_downloaded/      database (parquet) + country, region and framework tables
        │  Step 2  R/1-Extract-general_factsheet.R
        ▼
data/1_raw/db-general_factsheet.rds          all FAO member nations + all M49 regions
        │  Step 3  R/2-Transform-country.R  (+ R/2-transform/*.R)
        ▼
data/2_processed/db-general_factsheet-countries.rds   blocks per country
data/2_processed/status_overview.csv
        │  Step 4  R/3-Render-report.R  (or R/3-Render-report-parallel.R)
        │          report/template/general_factsheet/general_factsheet_report.qmd
        ▼
output/general_factsheet_report/<iso3c>.html
```

| Step | Script | What it does | Settings at the top |
|---|---|---|---|
| 1. Download | `R/0-Download_DB.R` | Downloads the four AFS DP files. Overwrites: you always get the latest data. | `download_dir`, `urls` |
| 2. Extract | `R/1-Extract-general_factsheet.R` | Keeps the countries of the chosen categories and **all** regions, and saves them with the reference tables. All countries are kept, not only the one of a report, because Outcome 1 compares a country with the other countries of its region. | `country_categories` (default `FAO MEMBER NATION`), `uid_keep` |
| 3. Transform | `R/2-Transform-country.R` | For each country builds its context (country, region, sub-region, World, peer countries) and computes every block of every outcome. An error in one block is recorded in that block; the rest still runs. Adds the platform links. | `countries`, `link_settings` |
| 4. Render | `R/3-Render-report.R` | Renders the Quarto template once per country. A failed country goes to the log; the others still run. The parallel version gives the same result faster. | `countries`, `skip_no_data`, `show_status` |

---

## The logic: outcomes, blocks and status

The transform turns the data of each country into **blocks**, one per element of the page. The rules of each block come from the specification PDF of its outcome.

| File | Outcome | Blocks |
|---|---|---|
| `R/2-transform/outcome1.R` | 1. Pre- and post-production | `a1`–`a3` output, productivity, value added; `b_crops`, `b_livestock` production mix and yields against the region; `c_fish`, `c_forest`; `d_fert`, `d_pest`, `d_water_share`, `d_water_eff` |
| `R/2-transform/outcome2.R` | 2. Food, nutrition and health | `a1`–`a3` hunger and food insecurity; `b1`–`b5` food supply and diets; `c1`–`c3` nutrition; `d1`, `d2` safe water and food waste |
| `R/2-transform/outcome3.R` | 3. Environment and natural resources | `a1_2` agricultural land and its categories, `a3` land trend; `b1` forest, `b2`, `b3` key biodiversity areas, `b4` fish stocks; `c1` nutrient use efficiency, `c2`, `c3` water stress; `d1` emissions, `d2` by component, `d3` emissions intensity |
| `R/2-transform/outcome4.R` | 4. Livelihoods, poverty and inequality | `a1`–`a4` employment (agrifood systems, structure, agriculture, informal); `b1`, `b2` women, men and young people in agriculture; `c1` poverty, `c2` gender income gap, `c3` Gini; `d1` holdings by size, `d2`–`d5` electricity, farm infrastructure, health services, schooling; `e1`–`e3` social protection and remittances |
| `R/2-transform/outcome_cross.R` | Cross-cutting: Outcomes 5 and 6, trade, socio-economic indicators | `a1`–`a3` resilience (food price anomalies, dietary sourcing flexibility, disaster loss); `b1`–`b6` means of implementation (orientation index, governance, financial and digital services); `c1`, `c3`–`c5` food trade; `d1`–`d10` socio-economic indicators |
| `R/2-transform/targets.R` | — | 2030 targets (same for every country), from Table A1 |
| `R/2-transform/links.R` | — | Links from each block to its indicators on the AFS Data Platform |
| `R/2-transform/utils.R` | — | Shared helpers, the block structure and the status values |

Each outcome file ends with two lists: `outcome*_blocks` (the function of each block) and `outcome*_uids` (the sub-indicators, `afs_uid`, each block uses).

**Every block has the same fields**: `status`, `note`, `values` (raw numbers and series), `display` (formatted text for the page), `years`, `unit`, `source`, `flag`, `compare` (World and region), `uid` and `links`. The **status** tells the template what to draw:

| Status | Meaning |
|---|---|
| `ok` | All values are there |
| `partial` | The main value is there, something else is missing (see `note`) |
| `threshold` | Only a text value such as `<2.5` is published |
| `no_data` | The platform has the indicator, but not for this country |
| `not_available` | The platform does not have the indicator, or the block is not computed yet |
| `no_uid` | The design asks for an indicator that has no `afs_uid` in the platform: the page says "No afs_uid given: please replace the indicator" |
| `error` | The computation failed (see `note`) |

To look at one country:

```r
db <- readRDS("data/2_processed/db-general_factsheet-countries.rds")
db$CHL$outcome1$a1$status
db$CHL$outcome1$a1$display
```

**Limits of the data.** The platform does not have everything the original Chile publication shows (for example single crops, land area, food supply by product, population aged 15–24). These limits are listed at the top of `R/1-Extract-general_factsheet.R`, and the block notes say which data is missing.

---

## Project folders

```
afsdp-factsheet-general/
├── afsdp-factsheet-general.Rproj   ← open this
├── main.R                          ← runs the pipeline
├── README.md                       ← this page
├── doc/
│   └── AFSDP_data_guide.md         ← the data: files, keys, columns, geography, pitfalls
├── R/
│   ├── 0-Download_DB.R             ← Step 1
│   ├── 1-Extract-general_factsheet.R  ← Step 2
│   ├── 2-Transform-country.R       ← Step 3 (runs R/2-transform/*.R)
│   ├── 2-transform/                ← one file per outcome + helpers, targets, links
│   ├── 3-Render-report.R           ← Step 4 (one country after the other)
│   ├── 3-Render-report-parallel.R  ← Step 4 (several at a time)
│   ├── 1-ETL.R, 2-Analysis.R       ← from the AFS DP template: one-country extract and example chart
├── report/
│   ├── template/general_factsheet/ ← the Quarto template: .qmd, assets/css, assets/R, assets/icons
│   ├── template/antarctica_factsheet/  ← a copy for Antarctica (no data: shows the empty boxes)
│   ├── 0-subindicators_availability_montitor/  ← which sub-indicators have data, by country and year
│   └── 1-indicator_mapping/        ← mapping of the factsheet items to the AFS sub-indicators
├── input/
│   ├── template/                   ← design mockups, specifications, modifications, targets (see above)
│   ├── tmp/                        ← the original SCOPE Chile publication
│   ├── icons/                      ← icon sets from the designs
│   └── factsheet_sources.csv       ← short and full names of the data sources
├── data/                           ← made by the scripts (not in git)
└── output/                         ← the rendered factsheets (not in git)
```

---

## Where to look

| I want to ... | Go to |
|---|---|
| understand a column, a key or a pitfall of the data | [doc/AFSDP_data_guide.md](doc/AFSDP_data_guide.md) (Sections 0 and 5) |
| know what a block must show and its rules | the specification PDF of the outcome in `input/template/` |
| change how a block is computed | `R/2-transform/outcome*.R` |
| change how a block looks | `report/template/general_factsheet/` (`.qmd`, `assets/R/`, `assets/css/`) |
| change a 2030 target | `R/2-transform/targets.R` |
| add or rename a data source | `input/factsheet_sources.csv` |
| see which blocks lack data, and where | `data/2_processed/status_overview.csv` |
| see which sub-indicator feeds which item | `report/1-indicator_mapping/report_indicator_mapping.csv` |

## Rules to keep

- Work inside the project (`.Rproj`); paths are relative.
- Identify data only by the three keys: `afs_uid` (sub-indicator), `afs_m49_code` (area, as text: `"152"`), `afs_year`.
- Country names and groups come from `dim_area` (FAO NOCS), region names from `dim_region`; never from the source's `area_name`.
- The page shows only what the platform has: when data is missing, set the right status and note; do not hard-code values.
- Regional comparison (`compare_region()` in `R/2-transform/utils.R`): the M49 sub-region; when the sub-region has no published value for an element, the M49 region. Regional values are only those published by the platform, never computed; when neither has a value, the region is left out.
- Points a reviewer must check go in the block note (`status_overview.csv`) and in the "To be confirmed" box of the Notes page (`REVIEW_NOTES` in the template). `check_block()` in `R/2-transform/utils.R` adds to every note the values flagged U (low reliability) and latest years before 2020.
- Keep `data/` and `output/` out of git.
