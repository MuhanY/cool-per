source("R/01_data_prep.R")

# Table 1: Baseline characteristics and outcomes by 12-month AF burden group
tbl1 = tbl_summary(
  data = df_analysis %>%
    mutate(
      hospital_visit_hcru  = hospital_visit,
      any_intervention_hcru = any_intervention,
      any_HCRU = as.integer(hospital_visit == 1 | any_intervention == 1)
    ) %>%
    select(
      # Demographics
      age, sex, bmi,
      # AF classification
      af_subtype, CHA2DS2_VASc,
      # Baseline QoL
      SF36, PCS_b, MCS_b, EHRA_Sx,
      # Pre-cryo burden
      PreCryoILRburden,
      # Cardiac
      LA_APdialeter, LAVI, LVEF,
      # Medications
      AAD, Anticoagulation,
      # Procedure
      Ablation_sec, Procedure_sec,
      # Outcomes
      FU_12mo_ILRAFburden, burden_change_12mo,
      After_blanking_any_recur_ILR, recurrence_pattern,
      # Interventions
      RC_RedoRFCAorMAZE, DCC_after_cryo, RFCA_after_cryo, MAZE_after_cryo, any_intervention,
      # Hospitalization
      hospital_visit_hcru, anyadmin1yr, anyERin1yr, any_HCRU,
      # QoL changes
      sf36_change, pcs_change, mcs_change, ehra_change_cat,
      # Group
      burden_group
    ),
  by = burden_group,
  missing = "no",
  statistic = list(all_continuous() ~ "{mean} ({sd})"),
  digits = list(all_continuous() ~ c(1, 1))
) %>%
  add_p() %>%
  add_overall()

# Save to CSV
tbl1 %>%
  as_tibble() %>%
  write_csv(file.path(OUTPUT_DIR, "tables", "table1.csv"))

cat("Table 1 saved to", file.path(OUTPUT_DIR, "tables", "table1.csv"), "\n")
