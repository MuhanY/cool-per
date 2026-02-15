# =============================================================================
# COOLPER Analysis — Combined Script
# Single-file version of the modular R/ pipeline.
# Place data files in the DATA_DIR folder and run this script in its entirety.
# =============================================================================


# =============================================================================
# 0. Setup
# =============================================================================

library(readxl)
library(writexl)
library(tidyverse)
library(haven)
library(ggpubr)
library(car)
library(gtsummary)
library(ggbeeswarm)
library(patchwork)
library(cowplot)
library(broom)

# -- Paths (edit these) -------------------------------------------------------
DATA_DIR   = "data"
OUTPUT_DIR = "output"

dir.create(file.path(OUTPUT_DIR, "figures"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(OUTPUT_DIR, "tables"),  recursive = TRUE, showWarnings = FALSE)

# -- Common theme --------------------------------------------------------------
theme_coolper = theme_minimal() +
  theme(
    plot.background  = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    strip.text       = element_text(size = 12, face = "bold"),
    axis.title.x     = element_text(size = 12, face = "bold", margin = margin(t = 10)),
    axis.title.y     = element_text(size = 12, face = "bold", margin = margin(r = 10)),
    axis.text.x      = element_text(size = 12),
    axis.text.y      = element_text(size = 12),
    plot.title       = element_text(hjust = 0.5, face = "bold", size = 12)
  )

# -- Color palettes ------------------------------------------------------------
colors_ehra   = c("Worsened" = "#358494", "Unchanged" = "#d02c43", "Improved" = "#236347")
colors_burden = c("<0.1%" = "#E41A1C", "0.1 to <10%" = "#377EB8", "\u226510%" = "#4DAF4A")
colors_pcsmcs = c("PCS" = "#E41A1C", "MCS" = "#377EB8")

# -- Helpers -------------------------------------------------------------------

format_p = function(p, digits = 3) {
  if (p < 0.001) return("p<0.001")
  paste0("p=", formatC(round(p, digits), format = "f", digits = digits))
}

format_delta_p = function(baseline, followup, test = "t") {
  complete = complete.cases(baseline, followup)
  bl = baseline[complete]
  fu = followup[complete]
  delta  = fu - bl
  d_mean = mean(delta)
  d_sd   = sd(delta)
  if (test == "wilcox") {
    p = wilcox.test(bl, fu, paired = TRUE)$p.value
  } else {
    p = t.test(bl, fu, paired = TRUE)$p.value
  }
  paste0("\u0394=", round(d_mean, 1), "\u00B1", round(d_sd, 1), "\n", format_p(p))
}

wald_ci = function(n_event, n_total) {
  p  = n_event / n_total
  se = sqrt(p * (1 - p) / n_total)
  list(
    percentage = p * 100,
    lower_ci   = pmax((p - 1.96 * se) * 100, 0),
    upper_ci   = pmin((p + 1.96 * se) * 100, 100)
  )
}


# =============================================================================
# 1. Data Preparation
# =============================================================================

# == Load SPSS data ============================================================
CP_raw = read_sav(file.path(DATA_DIR, "COOLPER.sav"))

for (i in seq_along(CP_raw)) {
  attr(CP_raw[[i]], "format.spss")   = NULL
  attr(CP_raw[[i]], "display_width") = NULL
  attr(CP_raw[[i]], "names")         = NULL
}

# == Load rechecked SF-36 ======================================================
sf_recheck = read_excel(file.path(DATA_DIR, "COOLPER_SF36.xlsx"),
                         sheet = "Sheet1", col_names = TRUE, na = "NA")

# == Column selection with rechecked SF-36 =====================================
CP_select = CP_raw %>%
  select(-c(SF36, FU_12mo_SF36)) %>%
  left_join(
    sf_recheck %>%
      transmute(Study_number = ID,
                SF36         = `baseline`,
                FU_12mo_SF36 = `12mo`,
                PCS_b, MCS_b, PCS_12mo, MCS_12mo),
    by = "Study_number"
  ) %>%
  select(
    id = "Study_number", sex = "Genter", age = "Age", ht = "Height", wt = "Weight", bmi = "BMI",
    Holter_100percentAF,
    AF_onset, PeAF_onset, PAFtoPeAFday, CryoDate,
    Initial_AF_type,
    SF36, EHRA_Sx, EHRA_Sx_cod,
    HTN:Stroke_TIA, SHD, CHA2DS2_VASc,
    Hx_DCC, DCC_result, AFrecurfromDCCday,
    WBC:Tbil,
    LA_APdialeter, LAV, LAVI = "LVAI", LVEF,
    BB:AAD, RAS_blocker, Statin, Anticoagulation, Antiplatelet,
    PreCryoILRburden,
    Type = "ChoiClassification1",
    PerAF7 = "ChoiClassification2",
    Ablation_sec, Abl_min, Procedure_sec, Procedure_min, Fluroro_sec, Fluoro_min,
    LSPV_app_no:RIPV_singleshot_success,
    AF_termination,
    FU_CryoTo1mo:FU_12mo_EHRA_code, FU_12mo_SF36, PCS_b, MCS_b, PCS_12mo, MCS_12mo,
    FU_3moTo6mo_sum:FU_9to12_burden_day,
    Total_burden_after_blanking, Zero_burden_after_blanking,
    RC_CryoTo1mo:RC9moTo12mo,
    RC_RedoRFCAorMAZE,
    Burden_Change,
    After_blanking_any_recur_ILR, Recur_type,
    FU_firstrecur, ECGrecurafterblank, CryoToECGrecur
  )

# Recurrence reclassification based on ILR tracing re-review
CP_select$Recur_type[CP_select$id %in% c("SMC_COOLPER_022", "COOL-PER_066")] = 1

# == Load outcome data =========================================================
outcome_df = read_csv(file.path(DATA_DIR, "COOLPER_outcomes.csv"), show_col_types = FALSE)

CP_select = CP_select %>%
  left_join(
    outcome_df %>%
      rename(id = `study number`) %>%
      select(id, last_fu_days, stroke:Bleeding_days),
    by = "id"
  )

# == Build analysis dataframe ==================================================
df_analysis = CP_select %>%
  filter(!is.na(FU_6mo_ILRAFburden),
         !is.na(FU_9mo_ILRAFburden),
         !is.na(FU_12mo_ILRAFburden)) %>%

  # -- Burden groups -----------------------------------------------------------
  mutate(
    burden_group = case_when(
      FU_12mo_ILRAFburden < 0.1  ~ "<0.1%",
      FU_12mo_ILRAFburden < 10   ~ "0.1 to <10%",
      FU_12mo_ILRAFburden >= 10  ~ "\u226510%"
    ),
    burden_group = factor(burden_group, levels = c("<0.1%", "0.1 to <10%", "\u226510%"))
  ) %>%

  # -- AF subtype --------------------------------------------------------------
  mutate(
    af_subtype = ifelse(PerAF7 == 2, "Type II", "Type I")
  ) %>%

  # -- PeAF duration -----------------------------------------------------------
  mutate(
    PeAF_duration    = as.numeric(CryoDate - PeAF_onset),
    duration_over1yr = as.integer(PeAF_duration > 365),
    PAFtoPeAFday2    = ifelse(Initial_AF_type == 1, PAFtoPeAFday, NA_real_),
    age65            = as.integer(age >= 65)
  ) %>%

  # -- QoL change scores -------------------------------------------------------
  mutate(
    sf36_change     = FU_12mo_SF36 - SF36,
    ehra_change     = FU_12mo_EHRA_code - EHRA_Sx_cod,
    pcs_change      = PCS_12mo - PCS_b,
    mcs_change      = MCS_12mo - MCS_b,
    pcs_improve_5pt = as.integer(pcs_change >= 5),
    mcs_improve_5pt = as.integer(mcs_change >= 5)
  ) %>%

  # -- EHRA change categories --------------------------------------------------
  mutate(
    ehra_change_cat = case_when(
      ehra_change >= 1  ~ "Worsened",
      ehra_change == 0  ~ "Unchanged",
      ehra_change <= -1 ~ "Improved"
    ),
    ehra_change_cat = factor(ehra_change_cat, levels = c("Worsened", "Unchanged", "Improved"))
  ) %>%

  # -- Burden change ------------------------------------------------------------
  mutate(
    burden_change_12mo     = FU_12mo_ILRAFburden - PreCryoILRburden,
    burden_change_12mo_pct = FU_12mo_ILRAFburden / PreCryoILRburden
  ) %>%

  # -- Post-cryo interventions -------------------------------------------------
  mutate(
    DCC_after_cryo  = as.integer(RC_CryoTo1mo == 1 | RC1moTo3mo == 1 | RC3moTo6mo == 1 |
                                   RC6moTo9mo == 1 | RC9moTo12mo == 1),
    RFCA_after_cryo = as.integer(RC_CryoTo1mo == 2 | RC1moTo3mo == 2 | RC3moTo6mo == 2 |
                                   RC6moTo9mo == 2 | RC9moTo12mo == 2),
    MAZE_after_cryo = as.integer(RC_CryoTo1mo == 3 | RC1moTo3mo == 3 | RC3moTo6mo == 3 |
                                   RC6moTo9mo == 3 | RC9moTo12mo == 3),
    intervention_type = case_when(
      MAZE_after_cryo == 1 ~ 3L,
      RFCA_after_cryo == 1 ~ 2L,
      DCC_after_cryo  == 1 ~ 1L,
      TRUE ~ 0L
    ),
    any_intervention = as.integer(intervention_type > 0)
  ) %>%

  # -- Post-cryo medication use ------------------------------------------------
  mutate(
    AAD_after_cryo = as.integer(FU_3mo_AAD == 1 | FU_6mo_AAD == 1 |
                                  FU_9mo_AAD == 1 | FU_12mo_AAD == 1),
    OAC_after_cryo = as.integer(FU_3mo_OAC == 1 | FU_6mo_OAC == 1 |
                                  FU_9mo_OAC == 1 | FU_12mo_OAC == 1)
  ) %>%

  # -- Recurrence pattern ------------------------------------------------------
  mutate(
    recur_type_label = case_when(
      Recur_type == 0 ~ "No recur",
      Recur_type == 1 ~ "PAF",
      Recur_type == 2 ~ "PeAF"
    ),
    recurrence_pattern = case_when(
      recur_type_label == "No recur" ~ "Regressed",
      af_subtype == "Type II" & recur_type_label == "PAF" ~ "Regressed",
      af_subtype == "Type I"  & recur_type_label == "PAF" ~ "Stationary",
      af_subtype == "Type II" & recur_type_label == "PeAF" ~ "Stationary",
      af_subtype == "Type I"  & recur_type_label == "PeAF" ~ "Progressed"
    ),
    recurrence_pattern = factor(recurrence_pattern,
                                 levels = c("Regressed", "Stationary", "Progressed"))
  ) %>%

  # -- Hospitalization variables (within 1 year) -------------------------------
  mutate(
    strokein1yr    = as.integer(stroke == 1 & stroke_days <= 365),
    CVadmin1yr     = as.integer(CV_adm == 1 & CV_adm_days <= 365),
    AFadmin1yr     = as.integer(AF_adm == 1 & AF_adm_days <= 365),
    ERCVin1yr      = as.integer(ER_CV == 1 & ER_CV_days <= 365),
    ERAFin1yr      = as.integer(ER_AF == 1 & ER_AF_days <= 365),
    Bleedingin1yr  = as.integer(Bleeding == 1 & Bleeding_days <= 365),
    anyadmin1yr    = as.integer(CVadmin1yr == 1 | AFadmin1yr == 1),
    anyERin1yr     = as.integer(ERCVin1yr == 1 | ERAFin1yr == 1),
    hospital_visit = as.integer(anyadmin1yr == 1 | anyERin1yr == 1)
  ) %>%

  # -- Convert SPSS-labelled columns to factors --------------------------------
  mutate(across(c("sex", "Type", "PerAF7", "AAD", "Anticoagulation", "AF_termination",
                   "FU_3mo_RC", "FU_6mo_RC", "FU_9mo_RC", "FU_12mo_RC"), as_factor)) %>%
  mutate(across(c("CHA2DS2_VASc", "LSPV_app_no", "RSPV_app_no",
                   "LIPV_app_no", "RIPV_app_no"), as.numeric)) %>%

  # -- CHA2DS2-VASc risk category (sex-adjusted) ------------------------------
  mutate(
    risk_category = case_when(
      sex == "Man"   & CHA2DS2_VASc >= 2 ~ "High",
      sex == "Woman" & CHA2DS2_VASc >= 3 ~ "High",
      sex == "Man"   & CHA2DS2_VASc >= 1 ~ "Intermediate",
      sex == "Woman" & CHA2DS2_VASc >= 2 ~ "Intermediate",
      TRUE ~ "Low"
    )
  )

cat("df_analysis:", nrow(df_analysis), "rows,", ncol(df_analysis), "columns\n")


# =============================================================================
# 2. Table 1: Baseline characteristics and outcomes by burden group
# =============================================================================

tbl1 = tbl_summary(
  data = df_analysis %>%
    mutate(
      hospital_visit_hcru  = hospital_visit,
      any_intervention_hcru = any_intervention,
      any_HCRU = as.integer(hospital_visit == 1 | any_intervention == 1)
    ) %>%
    select(
      age, sex, bmi,
      af_subtype, CHA2DS2_VASc,
      SF36, PCS_b, MCS_b, EHRA_Sx,
      PreCryoILRburden,
      LA_APdialeter, LAVI, LVEF,
      AAD, Anticoagulation,
      Ablation_sec, Procedure_sec,
      FU_12mo_ILRAFburden, burden_change_12mo,
      After_blanking_any_recur_ILR, recurrence_pattern,
      RC_RedoRFCAorMAZE, DCC_after_cryo, RFCA_after_cryo, MAZE_after_cryo, any_intervention,
      hospital_visit_hcru, anyadmin1yr, anyERin1yr, any_HCRU,
      sf36_change, pcs_change, mcs_change, ehra_change_cat,
      burden_group
    ),
  by = burden_group,
  missing = "no",
  statistic = list(all_continuous() ~ "{mean} ({sd})"),
  digits = list(all_continuous() ~ c(1, 1))
) %>%
  add_p() %>%
  add_overall()

tbl1 %>%
  as_tibble() %>%
  write_csv(file.path(OUTPUT_DIR, "tables", "table1.csv"))

cat("Table 1 saved.\n")


# =============================================================================
# 3. Figure 1: EHRA symptom score changes by burden group
# =============================================================================

df_ehra = df_analysis %>%
  filter(!is.na(ehra_change_cat)) %>%
  group_by(burden_group) %>%
  count(ehra_change_cat) %>%
  mutate(
    percentage = n * 100 / sum(n),
    se         = sqrt((percentage / 100) * (1 - percentage / 100) / sum(n)),
    lower_ci   = pmax(percentage - 1.96 * se * 100, 0),
    upper_ci   = percentage + 1.96 * se * 100
  ) %>%
  ungroup()

df_ehra = df_ehra %>%
  complete(burden_group, ehra_change_cat,
           fill = list(n = 0, percentage = 0, se = 0, lower_ci = 0, upper_ci = 0))

fig1 = ggplot(df_ehra, aes(x = ehra_change_cat, y = percentage, fill = ehra_change_cat)) +
  geom_bar(stat = "identity", color = "Black", linewidth = 0.8) +
  geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci), width = 0.2, linewidth = 0.6) +
  facet_grid(. ~ burden_group, scales = "free_x", space = "free_x") +
  scale_fill_manual(values = colors_ehra) +
  theme_coolper +
  theme(
    legend.position = "none",
    axis.text.x     = element_text(size = 12, angle = 45, hjust = 1)
  ) +
  labs(
    title = "Post-CBA AF burden at 1-year follow-up",
    x     = "EHRA symptom score changes before and after CBA",
    y     = "Symptom change percentage (%)"
  ) +
  geom_text(aes(label = round(percentage, 1)),
            hjust = -0.15, vjust = -0.6, size = 4, color = "black")

ggsave(file.path(OUTPUT_DIR, "figures", "fig1_symptoms.tif"),
       plot = fig1, width = 19.4, height = 15.32, units = "cm",
       device = "tiff", dpi = 600, compression = "lzw")

cat("Figure 1 saved.\n")


# =============================================================================
# 4. Figure 2: SF-36 / PCS / MCS trajectory by burden group
# =============================================================================

# -- Panel B: PCS/MCS trajectory -----------------------------------------------

score_long = df_analysis %>%
  filter(!is.na(pcs_change)) %>%
  select(burden_group, PCS_b, PCS_12mo, MCS_b, MCS_12mo) %>%
  pivot_longer(cols = c(PCS_b, PCS_12mo, MCS_b, MCS_12mo),
               names_to = "Measure_Time", values_to = "Score") %>%
  separate(Measure_Time, into = c("Measure", "Timepoint"), sep = "_") %>%
  mutate(Timepoint = factor(Timepoint, levels = c("b", "12mo"),
                            labels = c("Baseline", "12 Months")))

score_annotations = df_analysis %>%
  filter(!is.na(pcs_change)) %>%
  group_by(burden_group) %>%
  summarise(
    PCS_label = format_delta_p(PCS_b, PCS_12mo, test = "wilcox"),
    MCS_label = format_delta_p(MCS_b, MCS_12mo, test = "wilcox"),
    .groups = "drop"
  ) %>%
  pivot_longer(cols = c(PCS_label, MCS_label),
               names_to = "Measure", values_to = "p_value") %>%
  mutate(Measure = sub("_label", "", Measure))

score_positions = score_long %>%
  group_by(burden_group, Measure) %>%
  summarise(mean_score = mean(Score, na.rm = TRUE), .groups = "drop") %>%
  group_by(burden_group) %>%
  summarise(
    pcs_y = min(mean_score) - 1,
    mcs_y = max(mean_score) + 2,
    .groups = "drop"
  )

score_p_values = score_annotations %>%
  left_join(score_positions, by = "burden_group") %>%
  mutate(
    x = ifelse(Measure == "PCS", 1.7, 1.4),
    y = ifelse(Measure == "PCS", pcs_y, mcs_y)
  )

fig2b = ggplot(score_long, aes(x = Timepoint, y = Score, group = Measure, color = Measure)) +
  stat_summary(fun = mean, geom = "line", aes(linetype = Measure), linewidth = 1) +
  stat_summary(fun = mean, geom = "point", size = 3) +
  stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.2) +
  facet_wrap(~ burden_group) +
  labs(x = "Timepoint", y = "Mean QoL Score", color = "SF-36", linetype = "SF-36") +
  scale_color_manual(values = colors_pcsmcs) +
  theme_coolper +
  theme(
    legend.position = "bottom",
    axis.title.x    = element_blank()
  ) +
  geom_text(data = score_p_values,
            aes(x = x, y = y, label = p_value),
            inherit.aes = TRUE, size = 3.5) +
  ggtitle("(B)") +
  theme(plot.title = element_text(hjust = -0.10, vjust = 1, size = 14))

ggsave(file.path(OUTPUT_DIR, "figures", "fig2b_pcsmcs.tif"),
       plot = fig2b, width = 15.4, height = 15.4, units = "cm",
       device = "tiff", dpi = 600, compression = "lzw")

# -- Panel A: Total SF-36 trajectory -------------------------------------------

score_long_total = df_analysis %>%
  mutate(Total_b = SF36, Total_12mo = FU_12mo_SF36) %>%
  select(burden_group, Total_b, Total_12mo) %>%
  pivot_longer(cols = c(Total_b, Total_12mo),
               names_to = "Measure_Time", values_to = "Score") %>%
  separate(Measure_Time, into = c("Measure", "Timepoint"), sep = "_") %>%
  mutate(Timepoint = factor(Timepoint, levels = c("b", "12mo"),
                            labels = c("Baseline", "12 Months")))

total_annotations = df_analysis %>%
  group_by(burden_group) %>%
  summarise(
    p_value = format_delta_p(SF36, FU_12mo_SF36, test = "t"),
    .groups = "drop"
  ) %>%
  mutate(Measure = "Total")

total_positions = score_long_total %>%
  group_by(burden_group) %>%
  summarise(mean_score = mean(Score, na.rm = TRUE), .groups = "drop")

total_p_values = total_annotations %>%
  left_join(total_positions, by = "burden_group") %>%
  mutate(
    x = 1.75,
    y = mean_score + 8
  )

fig2a = ggplot(score_long_total, aes(x = Timepoint, y = Score, group = Measure, color = Measure)) +
  stat_summary(fun = mean, geom = "line", linewidth = 1) +
  stat_summary(fun = mean, geom = "point", size = 3) +
  stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.2) +
  facet_wrap(~ burden_group) +
  labs(x = "Timepoint", y = "Mean QoL Score", color = "SF-36") +
  scale_color_manual(values = c("Total" = "black")) +
  theme_coolper +
  theme(
    legend.position = "bottom",
    axis.title.x    = element_blank()
  ) +
  geom_text(data = total_p_values,
            aes(x = x, y = y, label = p_value),
            inherit.aes = TRUE, size = 3.5) +
  ggtitle("(A)") +
  theme(plot.title = element_text(hjust = -0.12, vjust = 1, size = 14))

ggsave(file.path(OUTPUT_DIR, "figures", "fig2a_total.tif"),
       plot = fig2a, width = 15.4, height = 15.4, units = "cm",
       device = "tiff", dpi = 600, compression = "lzw")

cat("Figure 2 panels saved.\n")


# =============================================================================
# 5. Figure 3: Healthcare resource utilization by burden group
# =============================================================================

make_hcru_plot = function(data, vars, labels, colors,
                          include_ci = TRUE, tag = NULL,
                          y_bracket = 85, h_bracket = 5) {

  df_plot = data %>%
    pivot_longer(all_of(vars), names_to = "variable", values_to = "value") %>%
    group_by(burden_group, variable) %>%
    summarise(
      count = sum(value == 1, na.rm = TRUE),
      total = n(),
      .groups = "drop"
    ) %>%
    mutate(
      p          = count / total,
      percentage = p * 100,
      se         = sqrt(p * (1 - p) / total),
      CI_lower   = pmax((p - 1.96 * se) * 100, 0),
      CI_upper   = pmin((p + 1.96 * se) * 100, 100),
      variable   = factor(variable, levels = vars, labels = labels),
      burden_group = factor(
        burden_group,
        levels = c("<0.1%", "0.1 to <10%", "\u226510%"),
        labels = c("<0.1%", "0.1\u2013<10%", "\u226510%")
      )
    )

  pval_labels = sapply(vars, function(v) {
    tbl = table(data[[v]], data$burden_group)
    p = tryCatch(
      fisher.test(tbl)$p.value,
      error = function(e) chisq.test(tbl)$p.value
    )
    format_p(p)
  })

  pvals_df = data.frame(
    variable = factor(labels, levels = labels),
    xstart   = 1, xmid = 2, xend = 3,
    y        = y_bracket,
    label    = pval_labels,
    stringsAsFactors = FALSE
  )

  plt = ggplot(df_plot, aes(x = burden_group, y = percentage, fill = variable)) +
    geom_bar(stat = "identity", position = position_dodge(width = 0.9),
             color = "black", linewidth = 0.8)

  if (include_ci) {
    plt = plt +
      geom_errorbar(aes(ymin = CI_lower, ymax = CI_upper),
                    width = 0.2, position = position_dodge(width = 0.9))
  }

  plt = plt +
    geom_text(aes(label = sprintf("%.1f%%", percentage)),
              position = position_dodge(width = 0.9),
              vjust = -0.6, hjust = -0.05, size = 2.7) +
    geom_segment(data = pvals_df,
                 aes(x = xstart, xend = xend, y = y, yend = y),
                 inherit.aes = FALSE) +
    geom_segment(data = pvals_df,
                 aes(x = xstart, xend = xstart, y = y - h_bracket, yend = y),
                 inherit.aes = FALSE) +
    geom_segment(data = pvals_df,
                 aes(x = xmid, xend = xmid, y = y - h_bracket * 0.6, yend = y),
                 inherit.aes = FALSE) +
    geom_segment(data = pvals_df,
                 aes(x = xend, xend = xend, y = y - h_bracket, yend = y),
                 inherit.aes = FALSE) +
    geom_text(data = pvals_df,
              aes(x = xmid, y = y + h_bracket * 0.4, label = label),
              inherit.aes = FALSE, fontface = "bold", size = 3) +
    scale_fill_manual(values = colors) +
    scale_y_continuous(limits = c(0, 100), expand = c(0, 0)) +
    facet_wrap(~ variable, nrow = 1) +
    theme_coolper +
    theme(
      legend.position = "none",
      axis.text.x     = element_text(size = 9.5, angle = 0, hjust = 0.5)
    ) +
    labs(
      x   = "Post-CBA AF Burden",
      y   = "Percentage (%)",
      tag = tag
    ) +
    theme(
      plot.tag          = element_text(face = "bold", size = 14),
      plot.tag.position = c(0.02, 0.98)
    )

  plt
}

pA = make_hcru_plot(
  df_analysis,
  vars   = c("any_intervention", "DCC_after_cryo", "RFCA_after_cryo", "MAZE_after_cryo"),
  labels = c("Any Intervention", "DC Cardioversion", "Redo AF Ablation", "AF Surgery"),
  colors = c("#E41A1C", "#377EB8", "#4DAF4A", "#FFFF33"),
  tag    = "(A)"
) + labs(title = "Rhythm Control Intervention")

pB = make_hcru_plot(
  df_analysis,
  vars   = c("hospital_visit", "anyadmin1yr", "anyERin1yr"),
  labels = c("Any Encounter", "Hospitalization", "ER Visit"),
  colors = c("#984EA3", "#FF7F00", "#FFFF33"),
  tag    = "(B)"
) + labs(title = "CV Hospitalization and ER Visit")

fig3 = pA | pB

ggsave(file.path(OUTPUT_DIR, "figures", "fig3_hcru.tif"),
       plot = fig3, width = 38.4, height = 16.32, units = "cm",
       device = "tiff", dpi = 600, compression = "lzw")

cat("Figure 3 saved.\n")


# =============================================================================
# 6. Supplementary Tables S3-S5
# =============================================================================

# -- Table S3: AF burden outcomes by recurrence pattern (Type II only) ---------

tbl_s3 = tbl_summary(
  data = df_analysis %>%
    filter(af_subtype == "Type II") %>%
    mutate(
      improved_qol  = as.integer(sf36_change > 0),
      ehra_improved = as.integer(ehra_change_cat == "Improved")
    ) %>%
    select(
      recurrence_pattern,
      RC_RedoRFCAorMAZE, DCC_after_cryo, RFCA_after_cryo, MAZE_after_cryo,
      any_intervention,
      PreCryoILRburden, FU_12mo_ILRAFburden, burden_group,
      burden_change_12mo, burden_change_12mo_pct, Burden_Change,
      SF36, PCS_b, MCS_b, FU_12mo_SF36, PCS_12mo, MCS_12mo,
      EHRA_Sx, FU_12mo_EHRA,
      ehra_change, ehra_change_cat, ehra_improved,
      sf36_change, mcs_change, pcs_change,
      improved_qol
    ),
  by = recurrence_pattern,
  missing = "no",
  statistic = list(all_continuous() ~ "{mean} ({sd})"),
  digits = list(all_continuous() ~ c(1, 1))
) %>%
  add_p() %>%
  add_overall()

tbl_s3 %>%
  as_tibble() %>%
  write_csv(file.path(OUTPUT_DIR, "tables", "table_s3.csv"))

# -- Table S4: OAC use by CHA2DS2-VASc risk x burden group --------------------

oac_table = df_analysis %>%
  filter(risk_category == "High") %>%
  select(burden_group, FU_12mo_OAC) %>%
  table()

oac_fisher = fisher.test(oac_table)

cat("\n--- Table S4: OAC by CHA2DS2-VASc risk and burden ---\n")
print(oac_table)
cat("Fisher exact p =", oac_fisher$p.value, "\n")

oac_full = df_analysis %>%
  select(burden_group, FU_12mo_OAC, risk_category) %>%
  table()

oac_df = df_analysis %>%
  group_by(risk_category, burden_group) %>%
  summarise(
    n         = n(),
    n_on_oac  = sum(FU_12mo_OAC == 1, na.rm = TRUE),
    pct_oac   = n_on_oac / n * 100,
    .groups   = "drop"
  )

write_csv(oac_df, file.path(OUTPUT_DIR, "tables", "table_s4.csv"))

# -- Table S5: Logistic regression for OAC use at 12 months --------------------

model_cat = glm(
  FU_12mo_OAC ~ factor(burden_group) + age + sex + bmi + CHA2DS2_VASc +
    intervention_type + FU_12mo_AAD,
  data   = df_analysis,
  family = binomial
)

model_cont = glm(
  FU_12mo_OAC ~ FU_12mo_ILRAFburden + age + sex + bmi + CHA2DS2_VASc +
    intervention_type + FU_12mo_AAD,
  data   = df_analysis,
  family = binomial
)

tidy_cat  = tidy(model_cat,  exponentiate = TRUE, conf.int = TRUE)
tidy_cont = tidy(model_cont, exponentiate = TRUE, conf.int = TRUE)

regression_results = bind_rows(
  tidy_cat  %>% mutate(model = "Categorical burden"),
  tidy_cont %>% mutate(model = "Continuous burden")
)

write_csv(regression_results, file.path(OUTPUT_DIR, "tables", "table_s5.csv"))

cat("Supplementary tables S3-S5 saved.\n")


# =============================================================================
# 7. Supplementary Figures S2-S5
# =============================================================================

# -- Figure S2: Pre/post burden waterfall plot ---------------------------------

waterfall_df = df_analysis %>%
  select(pre = PreCryoILRburden, post = FU_12mo_ILRAFburden) %>%
  arrange(post) %>%
  mutate(row_id = row_number()) %>%
  pivot_longer(cols = c("pre", "post"), names_to = "type", values_to = "value") %>%
  mutate(type = factor(type, levels = c("pre", "post")))

fig_s2 = ggplot(waterfall_df, aes(x = factor(row_id), y = value, fill = type)) +
  geom_bar(stat = "identity", position = "identity", alpha = 0.5) +
  labs(x = "Participants", y = "AF burden (%)") +
  theme_minimal() +
  theme(axis.text.x = element_blank()) +
  scale_fill_manual(
    name   = "",
    labels = c("Pre-CBA AF burden", "AF burden at \n1-year after CBA*"),
    values = c("pre" = "skyblue", "post" = "orange")
  )

ggsave(file.path(OUTPUT_DIR, "figures", "fig_s2.tif"),
       plot = fig_s2, width = 19.4, height = 15.32, units = "cm",
       device = "tiff", dpi = 600, compression = "lzw")

# -- Figure S3: Stacked intervention + hospitalization by burden ---------------

df_stack = bind_rows(
  df_analysis %>%
    select(burden_group, DCC_after_cryo, RFCA_after_cryo, MAZE_after_cryo) %>%
    pivot_longer(-burden_group, names_to = "segment", values_to = "value") %>%
    group_by(burden_group, segment) %>%
    summarise(count = sum(value, na.rm = TRUE),
              total = sum(!is.na(value)), .groups = "drop") %>%
    mutate(
      variable  = "Interventions",
      component = case_when(
        segment == "DCC_after_cryo"  ~ "DC Cardioversion",
        segment == "RFCA_after_cryo" ~ "Redo AF Ablation",
        segment == "MAZE_after_cryo" ~ "AF Surgery"
      )
    ),
  df_analysis %>%
    select(burden_group, anyadmin1yr, anyERin1yr) %>%
    pivot_longer(-burden_group, names_to = "segment", values_to = "value") %>%
    group_by(burden_group, segment) %>%
    summarise(count = sum(value, na.rm = TRUE),
              total = sum(!is.na(value)), .groups = "drop") %>%
    mutate(
      variable  = "Hospital Visit",
      component = case_when(
        segment == "anyadmin1yr" ~ "Cardiovascular\nHospitalization",
        segment == "anyERin1yr"  ~ "Emergency Visit"
      )
    )
) %>%
  mutate(
    percentage = count / total * 100,
    variable   = factor(variable, levels = c("Interventions", "Hospital Visit")),
    component  = factor(component, levels = c(
      "DC Cardioversion", "Redo AF Ablation", "AF Surgery",
      "Cardiovascular\nHospitalization", "Emergency Visit"
    ))
  )

fig_s3 = ggplot(df_stack, aes(x = variable, y = percentage, fill = component)) +
  geom_col(color = "black", linewidth = 0.8) +
  geom_text(aes(label = ifelse(percentage > 0, sprintf("%.1f%%", percentage), "")),
            position = position_stack(vjust = 0.5), size = 2.7) +
  scale_fill_manual(values = c(
    "DC Cardioversion"               = "#E41A1C",
    "Redo AF Ablation"               = "#377EB8",
    "AF Surgery"                     = "#4DAF4A",
    "Cardiovascular\nHospitalization" = "#984EA3",
    "Emergency Visit"                = "#FF7F00"
  )) +
  scale_y_continuous(limits = c(0, 100), expand = c(0, 0)) +
  facet_wrap(~ burden_group) +
  theme_minimal() +
  theme(
    legend.position  = "right",
    plot.background  = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    strip.text       = element_text(size = 12, face = "bold"),
    axis.title.x     = element_blank(),
    axis.title.y     = element_text(size = 12, face = "bold", margin = margin(r = 10)),
    axis.text.x      = element_text(size = 11, angle = 45, hjust = 1),
    axis.text.y      = element_text(size = 12),
    panel.spacing    = unit(1, "lines")
  ) +
  labs(y = "Percentage (%)", fill = "Component")

ggsave(file.path(OUTPUT_DIR, "figures", "fig_s3.tif"),
       plot = fig_s3, width = 16.4, height = 18.32, units = "cm",
       device = "tiff", dpi = 600, compression = "lzw")

# -- Figure S4: Symptom improvement by AF subtype and burden -------------------

df_symptom = df_analysis %>%
  filter(!is.na(ehra_change_cat)) %>%
  group_by(af_subtype, burden_group) %>%
  summarise(
    n_total    = n(),
    n_improved = sum(ehra_change_cat == "Improved"),
    .groups    = "drop"
  ) %>%
  mutate(
    EHRA_Improvement = n_improved / n_total * 100,
    se       = sqrt((EHRA_Improvement / 100) * (1 - EHRA_Improvement / 100) / n_total),
    lower_ci = pmax(EHRA_Improvement - 1.96 * se * 100, 0),
    upper_ci = EHRA_Improvement + 1.96 * se * 100
  ) %>%
  mutate(
    AF_subtype = case_when(
      af_subtype == "Type I"  ~ "High-burden paroxysmal AF",
      af_subtype == "Type II" ~ "ILR-confirmed persistent AF"
    )
  )

fig_s4 = ggplot(df_symptom, aes(x = burden_group, y = EHRA_Improvement, fill = burden_group)) +
  geom_bar(stat = "identity", color = "Black", linewidth = 0.8) +
  geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci), width = 0.2, linewidth = 0.6) +
  facet_grid(. ~ AF_subtype, scales = "free_x", space = "free_x") +
  scale_fill_manual(values = c("#E41A1C", "#377EB8", "#4DAF4A")) +
  theme_coolper +
  theme(
    legend.position = "none",
    axis.text.x     = element_text(size = 12)
  ) +
  labs(
    x = "Post-CBA AF Burden Group",
    y = "Symptom Improvement (%)"
  ) +
  geom_text(aes(label = sprintf("%.1f", EHRA_Improvement)),
            hjust = -0.4, vjust = -0.6, size = 4, color = "black")

ggsave(file.path(OUTPUT_DIR, "figures", "fig_s4.tif"),
       plot = fig_s4, width = 15.4, height = 15.4, units = "cm",
       device = "tiff", dpi = 600, compression = "lzw")

# -- Figure S5: Symptom improvement vs QoL (dual-axis triplet) ----------------

df_sx = df_analysis %>%
  mutate(
    sx_group = ifelse(ehra_change_cat %in% c("Worsened", "Unchanged"),
                      "Not improved", "Improved"),
    sx_group = factor(sx_group, levels = c("Not improved", "Improved"))
  ) %>%
  filter(!is.na(pcs_change))

score_long_sx = df_sx %>%
  select(sx_group, PCS_b, PCS_12mo, MCS_b, MCS_12mo) %>%
  pivot_longer(cols = c(PCS_b, PCS_12mo, MCS_b, MCS_12mo),
               names_to = "Measure_Time", values_to = "Score") %>%
  separate(Measure_Time, into = c("Measure", "Timepoint"), sep = "_") %>%
  mutate(Timepoint = factor(Timepoint, levels = c("b", "12mo"),
                            labels = c("Baseline", "12 Months")))

score_p_sx = df_sx %>%
  group_by(sx_group) %>%
  summarise(
    PCS_label = format_delta_p(PCS_b, PCS_12mo, test = "wilcox"),
    MCS_label = format_delta_p(MCS_b, MCS_12mo, test = "wilcox"),
    .groups = "drop"
  ) %>%
  pivot_longer(cols = c(PCS_label, MCS_label),
               names_to = "Measure", values_to = "p_value") %>%
  mutate(Measure = sub("_label", "", Measure))

sx_positions = score_long_sx %>%
  group_by(sx_group, Measure) %>%
  summarise(mean_score = mean(Score, na.rm = TRUE), .groups = "drop") %>%
  group_by(sx_group) %>%
  summarise(
    pcs_y = min(mean_score) - 2,
    mcs_y = max(mean_score) + 2,
    .groups = "drop"
  )

score_p_sx = score_p_sx %>%
  left_join(sx_positions, by = "sx_group") %>%
  mutate(
    x = ifelse(Measure == "PCS", 1.45, 1.6),
    y = ifelse(Measure == "PCS", pcs_y, mcs_y)
  )

burden_long_sx = df_sx %>%
  mutate(burden_b = PreCryoILRburden, burden_12mo = FU_12mo_ILRAFburden) %>%
  select(sx_group, burden_b, burden_12mo) %>%
  pivot_longer(cols = c(burden_b, burden_12mo),
               names_to = "Measure_Time", values_to = "Score") %>%
  separate(Measure_Time, into = c("Measure", "Timepoint"), sep = "_") %>%
  mutate(Timepoint = factor(Timepoint, levels = c("b", "12mo"),
                            labels = c("Baseline", "12 Months")))

scale_factor = 0.4
scale_plus   = 50

burden_p_sx = df_sx %>%
  group_by(sx_group) %>%
  summarise(
    p_value = {
      delta = FU_12mo_ILRAFburden - PreCryoILRburden
      d_pct = mean(delta / PreCryoILRburden * 100, na.rm = TRUE)
      d_sd  = sd(delta / PreCryoILRburden * 100, na.rm = TRUE)
      p     = t.test(PreCryoILRburden, FU_12mo_ILRAFburden, paired = TRUE)$p.value
      paste0(round(d_pct, 1), "\u00B1", round(d_sd, 1), "%\n", format_p(p))
    },
    y_pos = mean(FU_12mo_ILRAFburden) * scale_factor + scale_plus - 5,
    .groups = "drop"
  ) %>%
  mutate(Measure = "burden")

fig_s5 = ggplot(score_long_sx, aes(x = Timepoint, y = Score, group = Measure, color = Measure)) +
  stat_summary(fun = mean, geom = "line", aes(linetype = Measure), linewidth = 1) +
  stat_summary(fun = mean, geom = "point", size = 3) +
  stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.2) +
  facet_wrap(~ sx_group) +
  labs(x = "Timepoint", y = "Mean QoL Score", color = "SF-36", linetype = "") +
  scale_color_manual(values = c("PCS" = "#E41A1C", "MCS" = "#377EB8")) +
  scale_linetype_manual(values = c("PCS" = "dashed", "MCS" = "solid", "AF Burden" = "dotted")) +
  theme_coolper +
  theme(
    legend.position = "bottom",
    axis.title.x    = element_blank(),
    strip.text      = element_text(size = 12)
  ) +
  stat_summary(data = burden_long_sx,
               aes(x = Timepoint, y = Score * scale_factor + scale_plus,
                   group = sx_group, linetype = "AF Burden"),
               fun = mean, geom = "line", color = "black") +
  stat_summary(data = burden_long_sx,
               aes(x = Timepoint, y = Score * scale_factor + scale_plus, group = sx_group),
               fun.data = mean_se, geom = "errorbar", width = 0.2, color = "black") +
  scale_y_continuous(
    name      = "Mean QoL Score",
    expand    = expansion(mult = c(0.07, 0.13)),
    sec.axis  = sec_axis(~ (. - scale_plus) / scale_factor, name = "AF Burden (%)")
  ) +
  geom_text(data = score_p_sx,
            aes(x = x, y = y, label = p_value),
            inherit.aes = TRUE, size = 3.5) +
  geom_text(data = burden_p_sx,
            aes(x = 1.5, y = y_pos, label = p_value),
            inherit.aes = FALSE, size = 3.5) +
  ggtitle("Symptom improvement")

ggsave(file.path(OUTPUT_DIR, "figures", "fig_s5.tif"),
       plot = fig_s5, width = 15.4, height = 15.4, units = "cm",
       device = "tiff", dpi = 600, compression = "lzw")

cat("Supplementary figures S2-S5 saved.\n")
cat("All outputs generated.\n")
