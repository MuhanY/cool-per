# COOLPER

Analysis code for: **Cryoballoon Ablation for Atrial Fibrillation: AF Burden, Symptom Improvement, and Healthcare Resource Utilization** (Europace, 2025).

## Prerequisites

**R packages:**
```r
install.packages(c("readxl", "writexl", "tidyverse", "haven", "ggpubr", "car",
                    "gtsummary", "ggbeeswarm", "patchwork", "cowplot", "broom"))
```

**Data files** (not included — place in `DATA_DIR`):
- `COOLPER.sav` — Primary SPSS dataset
- `COOLPER_SF36.xlsx` — Validated SF-36 scores
- `COOLPER_outcomes.csv` — Hospitalization and clinical outcomes

## Usage

1. Edit `DATA_DIR` in `R/00_setup.R` to point to your data directory.
2. Source scripts in order:

```r
source("R/00_setup.R")
source("R/01_data_prep.R")

# Tables
source("R/02_table1.R")
source("R/06_supp_tables.R")

# Figures
source("R/03_fig1_symptoms.R")
source("R/04_fig2_qol.R")
source("R/05_fig3_hcru.R")
source("R/07_supp_figures.R")
```

Outputs are saved to `output/figures/` (TIF, 600 dpi) and `output/tables/` (CSV).

## File Structure

| Script | Output | Description |
|--------|--------|-------------|
| `00_setup.R` | — | Libraries, paths, common theme, helpers |
| `01_data_prep.R` | `df_analysis` | Load, clean, derive all variables (n=128) |
| `02_table1.R` | Table 1 CSV | Baseline characteristics by burden group |
| `03_fig1_symptoms.R` | Figure 1 TIF | EHRA symptom changes by burden |
| `04_fig2_qol.R` | Figure 2 TIF | SF-36 / PCS / MCS trajectory |
| `05_fig3_hcru.R` | Figure 3 TIF | Healthcare resource utilization |
| `06_supp_tables.R` | Tables S3–S5 CSV | Supplementary tables |
| `07_supp_figures.R` | Figures S2–S5 TIF | Supplementary figures |
