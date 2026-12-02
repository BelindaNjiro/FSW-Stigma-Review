# -----------------------------------------------------------------------------
# Forest-style plot: median stigma prevalence among FSW studies
#
# Groups:   Ever (top)  |  Recent (middle)  |  Overall (bottom summary)
# Shows:    per-study point estimates; subgroup and overall MEDIAN + IQR
#
# Note:     This is NOT an inverse-variance meta-analytic forest plot.
#           Per-study confidence intervals are not plotted because they were
#           not available in the source data. The "diamond" widths represent
#           the IQR across studies within each subgroup, not a pooled CI.
# -----------------------------------------------------------------------------
setwd("/Users/ke24664/Library/CloudStorage/OneDrive-UniversityofBristol/PhD Bristol Technical/FSW Review/Stigma Analyses")

library(readxl)
library(dplyr)
library(ggplot2)
library(forcats)
library(scales)

# 1. ---- load the data ------------------------------------------------------
d <- read_excel("stigma_forest_data.xlsx", sheet = "forest_data")

# 2. ---- build plotting order ------------------------------------------------
# Order of panels top → bottom
d <- d %>%
  mutate(
    recall_period = factor(recall_period, levels = c("Ever", "Recent", "Overall")),
    # within each subgroup: studies ascending, summary last
    sort_key = ifelse(row_type == "study", estimate, Inf),
    is_summary = row_type %in% c("subgroup_summary", "overall_summary")
  ) %>%
  arrange(recall_period, sort_key) %>%
  mutate(study = factor(study, levels = unique(study)))

# 3. ---- plot ----------------------------------------------------------------
p <- ggplot(d, aes(x = estimate, y = study)) +
  # study points
  geom_point(
    data = filter(d, !is_summary),
    size = 2.4, shape = 15, colour = "darkorchid"
  ) +
  # summary diamonds — use errorbarh for IQR and a larger diamond point
  geom_errorbarh(
    data = filter(d, is_summary),
    aes(xmin = lower_ci, xmax = upper_ci),
    height = 0.4, colour = "deepskyblue3", linewidth = 0.8
  ) +
  geom_point(
    data = filter(d, is_summary),
    size = 4, shape = 18, colour = "deepskyblue3"
  ) +
  # reference line at overall median
  geom_vline(
    xintercept = d$estimate[d$row_type == "overall_summary"],
    linetype = "dashed", colour = "black", linewidth = 0.3
  ) +
  # grouping into panels (Ever/Recent/Overall)
  facet_grid(recall_period ~ ., scales = "free_y", space = "free_y", switch = "y") +
  scale_x_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 1),
    breaks = seq(0, 1, 0.1),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  labs(
    x = "Stigma prevalence",
    y = NULL,
    title = "Median stigma prevalence among female sex workers",
    subtitle = "32 studies grouped by recall period (Ever vs Recent)"
  ) +
  theme_bw(base_size = 11) +
  theme(
    strip.placement    = "outside",
    strip.background.y = element_rect(fill = "grey92", colour = NA),
    strip.text.y.left  = element_text(angle = 0, face = "bold", hjust = 0),
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(colour = "grey90"),
    plot.title.position = "plot"
  )

print(p)

# 4. ---- save ----------------------------------------------------------------
# Portrait A4-ish: height scales to the number of rows
ggsave(
  filename = "forest_stigma_fsw.png",
  plot     = p,
  width    = 8,
  height   = 10,
  dpi      = 300,
  bg       = "white"
)

# Also save a vector version for the manuscript
ggsave(
  filename = "forest_stigma_fsw.pdf",
  plot     = p,
  width    = 8,
  height   = 10
)
