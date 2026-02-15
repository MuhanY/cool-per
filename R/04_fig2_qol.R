source("R/01_data_prep.R")

# Figure 2: SF-36 / PCS / MCS trajectory by burden group
# Panel A: Total SF-36
# Panel B: PCS and MCS

# =============================================================================
# Panel B: PCS/MCS trajectory
# =============================================================================

score_long = df_analysis %>%
  filter(!is.na(pcs_change)) %>%
  select(burden_group, PCS_b, PCS_12mo, MCS_b, MCS_12mo) %>%
  pivot_longer(cols = c(PCS_b, PCS_12mo, MCS_b, MCS_12mo),
               names_to = "Measure_Time", values_to = "Score") %>%
  separate(Measure_Time, into = c("Measure", "Timepoint"), sep = "_") %>%
  mutate(Timepoint = factor(Timepoint, levels = c("b", "12mo"),
                            labels = c("Baseline", "12 Months")))

# Compute delta +/- SD and p-values from data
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

# Compute annotation positions from mean scores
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

# =============================================================================
# Panel A: Total SF-36 trajectory
# =============================================================================

score_long_total = df_analysis %>%
  mutate(Total_b = SF36, Total_12mo = FU_12mo_SF36) %>%
  select(burden_group, Total_b, Total_12mo) %>%
  pivot_longer(cols = c(Total_b, Total_12mo),
               names_to = "Measure_Time", values_to = "Score") %>%
  separate(Measure_Time, into = c("Measure", "Timepoint"), sep = "_") %>%
  mutate(Timepoint = factor(Timepoint, levels = c("b", "12mo"),
                            labels = c("Baseline", "12 Months")))

# Compute delta +/- SD and p-values from data
total_annotations = df_analysis %>%
  group_by(burden_group) %>%
  summarise(
    p_value = format_delta_p(SF36, FU_12mo_SF36, test = "t"),
    .groups = "drop"
  ) %>%
  mutate(Measure = "Total")

# Position annotations near the midpoint of each trajectory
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
