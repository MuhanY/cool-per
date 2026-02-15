source("R/00_setup.R")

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
  # Filter to patients with complete 6/9/12-month burden data (n=128)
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
