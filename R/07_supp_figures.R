source("R/01_data_prep.R")

# =============================================================================
# Figure S2: Pre/post burden waterfall plot
# =============================================================================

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


# =============================================================================
# Figure S3: Stacked intervention + hospitalization by burden
# =============================================================================

df_stack = bind_rows(
  # Interventions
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
  # Hospital visits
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


# =============================================================================
# Figure S4: Symptom improvement by AF subtype and burden
# =============================================================================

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


# =============================================================================
# Figure S5: Symptom improvement vs QoL (dual-axis triplet)
# =============================================================================

# Binary symptom improvement grouping
df_sx = df_analysis %>%
  mutate(
    sx_group = ifelse(ehra_change_cat %in% c("Worsened", "Unchanged"),
                      "Not improved", "Improved"),
    sx_group = factor(sx_group, levels = c("Not improved", "Improved"))
  ) %>%
  filter(!is.na(pcs_change))

# PCS/MCS lines
score_long_sx = df_sx %>%
  select(sx_group, PCS_b, PCS_12mo, MCS_b, MCS_12mo) %>%
  pivot_longer(cols = c(PCS_b, PCS_12mo, MCS_b, MCS_12mo),
               names_to = "Measure_Time", values_to = "Score") %>%
  separate(Measure_Time, into = c("Measure", "Timepoint"), sep = "_") %>%
  mutate(Timepoint = factor(Timepoint, levels = c("b", "12mo"),
                            labels = c("Baseline", "12 Months")))

# QoL p-values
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

# Compute annotation positions from mean scores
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

# Burden lines (secondary axis)
burden_long_sx = df_sx %>%
  mutate(burden_b = PreCryoILRburden, burden_12mo = FU_12mo_ILRAFburden) %>%
  select(sx_group, burden_b, burden_12mo) %>%
  pivot_longer(cols = c(burden_b, burden_12mo),
               names_to = "Measure_Time", values_to = "Score") %>%
  separate(Measure_Time, into = c("Measure", "Timepoint"), sep = "_") %>%
  mutate(Timepoint = factor(Timepoint, levels = c("b", "12mo"),
                            labels = c("Baseline", "12 Months")))

# Dual-axis scaling
scale_factor = 0.4
scale_plus   = 50

# Burden p-values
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
    # Position annotation below the burden line (mapped to primary axis)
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
  # Burden trajectory on secondary axis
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
