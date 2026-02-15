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

# Format p-value as text
format_p = function(p, digits = 3) {
  if (p < 0.001) return("p<0.001")
  paste0("p=", formatC(round(p, digits), format = "f", digits = digits))
}

# Compute "delta +/- SD\np=X" annotation from paired pre/post vectors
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

# Compute Wald 95% CI for a proportion
wald_ci = function(n_event, n_total) {
  p  = n_event / n_total
  se = sqrt(p * (1 - p) / n_total)
  list(
    percentage = p * 100,
    lower_ci   = pmax((p - 1.96 * se) * 100, 0),
    upper_ci   = pmin((p + 1.96 * se) * 100, 100)
  )
}
