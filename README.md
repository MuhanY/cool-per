# COOL-PER

Analysis code for:

> **Atrial Fibrillation Burden and Symptom, Quality of Life, and Healthcare Resource Utilization after Cryoballoon Ablation in Persistent Atrial Fibrillation**
>
> Muhan Yeo\*, So-Ryoung Lee\*, JungMin Choi, Kyung-Yeon Lee, Hyo-Jeong Ahn, Soonil Kwon, Ji Hyun Lee, Youngjin Cho, Il-Young Oh, Hong-Euy Lim, Min-Soo Cho, Gi-Byoung Nam, Seil Oh, Young-Keun On&dagger;, Eue-Keun Choi&dagger;
>
> *Europace* (2025). https://doi.org/10.1093/europace/euaf150

## Study Overview

This is a secondary analysis of the multicenter COOL-PER trial, which enrolled 130 patients with early persistent AF who underwent cryoballoon ablation (CBA) with continuous rhythm monitoring via implantable loop recorder (ILR). Post-CBA AF burden was defined as the percentage of time in AF between 9 and 12 months after CBA and categorized as <0.1%, 0.1 to <10%, and &ge;10%.

### Key Findings

- **AF burden reduction**: Mean AF burden decreased from 77&plusmn;34% to 9&plusmn;21% at 1 year (p<0.001). 50.0% of patients achieved <0.1% burden, 28.5% fell within 0.1 to <10%, and 21.5% remained at &ge;10%.
- **AF subtypes**: Although all patients were clinically classified as persistent AF, ILR monitoring revealed that 25.4% actually had high-burden paroxysmal AF (episodes not persisting beyond 7 days).
- **Symptom improvement**: EHRA symptom improvement was highest in the <0.1% group (89.2%), followed by 0.1 to <10% (78.4%) and &ge;10% (46.4%) (p<0.001).
- **Quality of life**: Significant SF-36, PCS, and MCS improvement was observed in the <0.1% and 0.1 to <10% groups but not in the &ge;10% group.
- **Healthcare resource utilization**: Rhythm control interventions (29% vs 5.4% vs 1.5%, p<0.001) and CV-related hospitalizations or ER visits (43% vs 22% vs 7.7%, p<0.001) were significantly more frequent in the &ge;10% group.

These findings suggest that while complete AF elimination remains ideal, reducing AF burden below 10% provides meaningful clinical benefits in symptom relief, QoL improvement, and reduced healthcare utilization.

## Reproducing the Analysis

### Prerequisites

**R (&ge; 4.0)** with the following packages:

```r
install.packages(c("readxl", "writexl", "tidyverse", "haven", "ggpubr", "car",
                    "gtsummary", "ggbeeswarm", "patchwork", "cowplot", "broom"))
```

### Data

Data files are not included in this repository and are available from the corresponding author upon reasonable request. Place the following in the `data/` directory:

| File | Description |
|------|-------------|
| `COOLPER.sav` | Primary SPSS dataset (baseline, procedural, and follow-up variables) |
| `COOLPER_SF36.xlsx` | Validated SF-36, PCS, and MCS scores at baseline and 12 months |
| `COOLPER_outcomes.csv` | Hospitalization and clinical outcome events with time-to-event |

### Usage

**Option A** &mdash; Run modular scripts in order:

```r
source("R/00_setup.R")           # Libraries, paths, theme
source("R/01_data_prep.R")       # Data loading and variable derivation
source("R/02_table1.R")          # Table 1
source("R/03_fig1_symptoms.R")   # Figure 1
source("R/04_fig2_qol.R")       # Figure 2
source("R/05_fig3_hcru.R")      # Figure 3
source("R/06_supp_tables.R")    # Tables S3-S5
source("R/07_supp_figures.R")   # Figures S2-S5
```

**Option B** &mdash; Run the combined single-file version:

```r
source("COOLPER_analysis.R")
```

Edit `DATA_DIR` in `R/00_setup.R` (or at the top of `COOLPER_analysis.R`) to point to your data directory. Outputs are saved to `output/figures/` (TIF, 600 dpi) and `output/tables/` (CSV).

## Repository Structure

```
R/
  00_setup.R            Libraries, paths, common theme, helper functions
  01_data_prep.R        Load SPSS/Excel/CSV, clean, derive analysis variables (n=128)
  02_table1.R           Table 1: Baseline characteristics and outcomes by burden group
  03_fig1_symptoms.R    Figure 1: EHRA symptom score changes by burden group
  04_fig2_qol.R         Figure 2: SF-36 / PCS / MCS trajectory by burden group
  05_fig3_hcru.R        Figure 3: Healthcare resource utilization by burden group
  06_supp_tables.R      Tables S3-S5: Recurrence patterns, OAC use, logistic regression
  07_supp_figures.R     Figures S2-S5: Waterfall, stacked bars, subtype analysis, dual-axis QoL
COOLPER_analysis.R      Combined single-file version of the above pipeline
```

## Citation

> Yeo M\*, Lee S-R\*, Choi J, Lee K-Y, Ahn H-J, Kwon S, Lee JH, Cho Y, Oh I-Y, Lim H-E, Cho M-S, Nam G-B, Oh S, On Y-K&dagger;, Choi E-K&dagger;. Atrial Fibrillation Burden and Symptom, Quality of Life, and Healthcare Resource Utilization after Cryoballoon Ablation in Persistent Atrial Fibrillation. *Europace*. 2025. https://doi.org/10.1093/europace/euaf150
