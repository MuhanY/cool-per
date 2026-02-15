source("R/01_data_prep.R")

# Figure 3: Healthcare resource utilization by burden group
# Panel A: Rhythm control interventions
# Panel B: CV hospitalization and ER visit

# =============================================================================
# Helper: faceted percentage bar plot with comparison brackets
# =============================================================================
make_hcru_plot = function(data, vars, labels, colors,
                          include_ci = TRUE, tag = NULL,
                          y_bracket = 85, h_bracket = 5) {

  # Compute percentages and CIs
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

  # Compute p-values per variable (chi-squared or Fisher)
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

  # Build plot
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
    # Comparison brackets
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

# =============================================================================
# Build Figure 3
# =============================================================================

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
