# Global and Regional Variations in Human Development and Cancer in 2024  (GLOBOCAN 2024)

This repository contains the R script used to perform the data analyses and generate the main and supplementary figures for an associated research manuscript currently under peer review.

---

## Repository Structure

* `generate_figures.R` — Complete R script reproducing **Figures 1–6** and the **Supplementary Figure** (HDI longitudinal trajectories, global choropleth maps, ridgeline distributions, GAM regression curves, correlation matrices, and population/risk pyramids).

---

## Data Sources and Required Input Files

The analyses rely on publicly available datasets from the **International Agency for Research on Cancer (IARC) GLOBOCAN 2024** database and the **United Nations Development Programme (UNDP)** Human Development Report.

> **Note on Filenames:** The input filenames referenced inside `generate_figures.R` (e.g., `GLOBOCAN_2024.csv`, `data_def24.xlsx`, `data_asr_24.xlsx`) are **placeholder names**. Users reproducing the analyses must download the source datasets directly from IARC/UNDP and adapt the file paths/names in the script accordingly.

1. **`HDR25_Composite_indices_complete_time_series.csv`** *(placeholder name)*  
   * **Source:** UNDP Human Development Report 2025.
   * **Used in:** Figure 1A (longitudinal HDI time series from 1990 to 2023 and population-weighted trends).
2. **`GLOBOCAN_2024.csv`** *(placeholder name)*  
   * **Source:** IARC Global Cancer Observatory (GLOBOCAN 2024).
   * **Used in:** Figure 1B, Figure 3, and Figure 4.
3. **`GLOBOCAN2024.xlsx` & `GLOBOCAN2024_allsites.xlsx`** *(placeholder names)*  
   * **Source:** IARC Global Cancer Observatory (GLOBOCAN 2024).
   * **Used in:** Figure 2.
4. **`data_def24.xlsx` & `data_asr_24.xlsx`** *(placeholder names)*  
   * **Source:** Derived summary tables from GLOBOCAN 2024 (`Sheet 1`, `fig8`, `cuminci_20`, `cuminctop10`, `suppFig`).
   * **Used in:** Figure 5, Figure 6A–G, and Supplementary Figure.

### Required Column Structure for GLOBOCAN Input Files

To ensure compatibility with `generate_figures.R`, the primary GLOBOCAN input tables must contain the following columns:

| Column Name | Description |
| :--- | :--- |
| `cancer_code` | Numeric IARC GLOBOCAN cancer site identifier (e.g., `40` = All cancers excluding non-melanoma skin cancer). |
| `country_code` | Numeric IARC GLOBOCAN country/territory identifier. |
| `iso3` | 3-letter ISO 3166-1 alpha-3 country code (used for spatial joins in world maps). |
| `sex` | Sex indicator (`0` = both sexes, `1` = males, `2` = females). |
| `type` | Indicator type (`0` = incidence, `1` = mortality). |
| `cases` | Estimated number of new cancer cases or deaths in 2024. |
| `py` | Person-years at risk (population size). |
| `asr` | Age-standardized rate (ASIR or ASMR) per 100,000 population. |
| `id_label` | Country or territory name label. |
| `cancer_label` | Descriptive cancer site name (used in Figure 2 and Figure 4). |
| `HDI_both` | Continuous Human Development Index (HDI) value for each country. |
| `hdi_label` | Standard 4-tier HDI classification (`Low HDI`, `Medium HDI`, `High HDI`, `Very High HDI`). |
| `Class_HDI` | 6-tier GLOBOCAN HDI classification separating China and India (`Low HDI`, `Medium HDI`, `India`, `High HDI`, `China`, `Very High HDI`). |

*Note on derived summary sheets (`data_def24.xlsx` and `data_asr_24.xlsx`):*
* **`fig8` (Figure 5):** Requires `country_code`, `cancer_code`, `sex` (`Man`/`Woman`), and `new_cases` (in thousands).
* **`cuminci_20` & `cuminctop10` (Figure 6):** Require `Cancer`, `Type` (`0`/`1`), `HDI`, and `Cumulative.risk` / `Cumulative_risk` (%).
* **`suppFig` (Supplementary Figure):** Requires `Label`, `Sex` (`Man`/`Woman`), and `cases_new` (in thousands).

---

## Software Requirements & Dependencies

All analyses were conducted in **R** (v4.2.3). The following CRAN packages are required:

* Data manipulation & import: `tidyverse`, `dplyr`, `readxl`, `wbstats`, `countrycode`
* Visualization & layout: `ggplot2`, `ggrepel`, `ggpubr`, `patchwork`, `cowplot`, `scales`, `ggforce`, `ggridges`, `corrplot`, `viridis`, `png`
* Geospatial mapping: `sf`, `rnaturalearth`, `rnaturalearthdata`

### Session Info

```text
R version 4.2.3 (2023-03-15 ucrt)
Platform: x86_64-w64-mingw32/x64 (64-bit)
Running under: Windows 10 x64 (build 26200)

Matrix products: default

locale: LC_COLLATE=English_United Kingdom.utf8  LC_CTYPE=English_United Kingdom.utf8    LC_MONETARY=English_United Kingdom.utf8 LC_NUMERIC=C                            LC_TIME=English_United Kingdom.utf8    

attached base packages: stats     graphics  grDevices utils     datasets  methods   base     

loaded via a namespace (and not attached):
 knitr_1.43           xml2_1.3.4           magrittr_2.0.3      
 tidyselect_1.2.0     gt_0.9.0             R6_2.6.1            
 rlang_1.1.1          fastmap_1.1.1        fansi_1.0.4          stringr_1.6.0        dplyr_1.1.2          tools_4.2.3          broom.helpers_1.15.0 xfun_0.39            utf8_1.2.3           cli_3.6.1            htmltools_0.5.5      digest_0.6.31        tibble_3.2.1         lifecycle_1.0.5      purrr_1.0.1          tidyr_1.3.0          vctrs_0.6.3          glue_1.6.2           gtsummary_1.7.2.9000 stringi_1.7.12       compiler_4.2.3       pillar_1.9.0         generics_0.1.3       pkgconfig_2.0.3     
```

---

## Usage

1. Clone or download this repository to your local machine.
2. Download the required datasets from IARC GLOBOCAN 2024 and UNDP, ensuring their columns match the schema above, and update the placeholder filenames/paths in `generate_figures.R` as needed.
3. Open R or RStudio, set the working directory to the repository root (`setwd("path/to/repo")`), and run `generate_figures.R`. All output figures will be exported automatically as high-resolution `.pdf` and `.png` files.

---

## License

This code is released under the **MIT License**.
