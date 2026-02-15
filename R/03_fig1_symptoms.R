source("R/01_data_prep.R")

# Figure 1: EHRA symptom score changes by burden group

# Compute percentages with Wald CIs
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

# Auto-insert zero-count rows for missing factor combinations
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
