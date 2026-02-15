source("R/01_data_prep.R")

# =============================================================================
# Table S3: AF burden outcomes by recurrence pattern (Type II only)
# =============================================================================

tbl_s3 = tbl_summary(
  data = df_analysis %>%
    filter(af_subtype == "Type II") %>%
    mutate(
      improved_qol  = as.integer(sf36_change > 0),
      ehra_improved = as.integer(ehra_change_cat == "Improved")
    ) %>%
    select(
      recurrence_pattern,
      # Burden
      RC_RedoRFCAorMAZE, DCC_after_cryo, RFCA_after_cryo, MAZE_after_cryo,
      any_intervention,
      PreCryoILRburden, FU_12mo_ILRAFburden, burden_group,
      burden_change_12mo, burden_change_12mo_pct, Burden_Change,
      # QoL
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


# =============================================================================
# Table S4: OAC use by CHA2DS2-VASc risk x burden group
# =============================================================================

# Cross-tabulation
oac_table = df_analysis %>%
  filter(risk_category == "High") %>%
  select(burden_group, FU_12mo_OAC) %>%
  table()

oac_fisher = fisher.test(oac_table)

cat("\n--- Table S4: OAC by CHA2DS2-VASc risk and burden ---\n")
print(oac_table)
cat("Fisher exact p =", oac_fisher$p.value, "\n")

# Full cross-tab for all risk levels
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


# =============================================================================
# Table S5: Logistic regression for OAC use at 12 months
# =============================================================================

# Model A: burden as categorical predictor
model_cat = glm(
  FU_12mo_OAC ~ factor(burden_group) + age + sex + bmi + CHA2DS2_VASc +
    intervention_type + FU_12mo_AAD,
  data   = df_analysis,
  family = binomial
)

# Model B: burden as continuous predictor
model_cont = glm(
  FU_12mo_OAC ~ FU_12mo_ILRAFburden + age + sex + bmi + CHA2DS2_VASc +
    intervention_type + FU_12mo_AAD,
  data   = df_analysis,
  family = binomial
)

# Tidy output with ORs and CIs
tidy_cat  = tidy(model_cat,  exponentiate = TRUE, conf.int = TRUE)
tidy_cont = tidy(model_cont, exponentiate = TRUE, conf.int = TRUE)

regression_results = bind_rows(
  tidy_cat  %>% mutate(model = "Categorical burden"),
  tidy_cont %>% mutate(model = "Continuous burden")
)

write_csv(regression_results, file.path(OUTPUT_DIR, "tables", "table_s5.csv"))

cat("\nSupplementary tables S3-S5 saved.\n")
