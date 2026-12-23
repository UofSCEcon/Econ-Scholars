# ============================================================
# SCDE ECON Scholars | 12: PRINT-READABLE FOREST PLOTS
# ============================================================
# Use from scde-career-readiness project ROOT, after running
# scripts/regressions/10_fractional_logit.R to create effects.csv.
#
# Exports EXACTLY at the size of each picture currently placed
# in the 48 x 36-inch Career Readiness Poster.pptx (measured).
# Keeps the same model results; only display/labels change.
# No extra R packages beyond ggplot2 and dplyr.
# Output: outputs/poster_figures/poster_{geography,poverty,achievement}.png
# ============================================================

library(ggplot2)
library(dplyr)

input_file <- "outputs/regressions/fractional_logit/effects.csv"
output_dir <- "outputs/poster_figures"
if (!file.exists(input_file)) stop("Run 10_fractional_logit.R first: effects.csv not found.")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

effects <- read.csv(input_file, stringsAsFactors = FALSE)
stopifnot(all(c("outcome", "sample", "term", "contrast",
                "estimate", "conf.low", "conf.high") %in% names(effects)))
effects <- effects %>% filter(sample == "full")
stopifnot(nrow(effects) > 0)

# Consistent colors across poster figures.
POSTER_GARNET <- "#73000A"
POSTER_GOLD   <- "#AC7A3D"
POSTER_SLATE  <- "#607786"
POSTER_INK    <- "#262326"
POSTER_BG     <- "#F7F4F1"
POSTER_GRID   <- "#DED8D4"

# Use ONELINE labels for the full-width geography chart.
labels_wide <- c(
  overall_readiness    = "Overall readiness",
  cte_readiness        = "CTE",
  wbl_readiness        = "Work-based learning",
  assessment_readiness = "Assessment",
  asvab_readiness      = "ASVAB",
  credential_readiness = "Employability credential"
)
# Wrap the two long labels in the HALF-WIDTH forest plots.
# This permits larger font while retaining the data panel width.
labels_narrow <- c(
  overall_readiness    = "Overall readiness",
  cte_readiness        = "CTE",
  wbl_readiness        = "Work-based\nlearning",
  assessment_readiness = "Assessment",
  asvab_readiness      = "ASVAB",
  credential_readiness = "Employability\ncredential"
)

# This theme deliberately omits repeated captions; the Methods
# section on the poster already explains marginal effects/CIs.
# All text sizes are POINTS at the actual exported physical size.
forest_theme <- function(half_width = FALSE) {
  if (half_width) {
    title_size <- 28
    sub_size   <- 19
    row_size   <- 22
    tick_size  <- 21
    axis_size  <- 21
  } else {
    title_size <- 32
    sub_size   <- 22
    row_size   <- 25
    tick_size  <- 23
    axis_size  <- 23
  }
  theme_minimal(base_size = 22, base_family = "sans") +
    theme(
      plot.background    = element_rect(fill = POSTER_BG, color = NA),
      panel.background   = element_rect(fill = POSTER_BG, color = NA),
      panel.grid.major.x = element_line(color = POSTER_GRID, linewidth = 0.55),
      panel.grid.major.y = element_blank(),
      panel.grid.minor   = element_blank(),
      plot.title         = element_text(color = POSTER_GARNET, face = "bold",
                                        size = title_size, margin = margin(b = 5)),
      plot.subtitle      = element_text(color = POSTER_INK, size = sub_size,
                                        margin = margin(b = 9)),
      plot.caption       = element_blank(),
      axis.text.y        = element_text(color = POSTER_INK, size = row_size,
                                        lineheight = 0.95),
      axis.text.x        = element_text(color = POSTER_INK, size = tick_size),
      axis.title.x       = element_text(color = POSTER_INK, size = axis_size,
                                        margin = margin(t = 12)),
      axis.title.y       = element_blank(),
      legend.position    = "bottom",
      legend.title       = element_blank(),
      legend.text        = element_text(color = POSTER_INK, size = 22),
      legend.key         = element_rect(fill = POSTER_BG, color = NA),
      legend.key.width   = grid::unit(25, "pt"),
      legend.spacing.x   = grid::unit(12, "pt"),
      plot.margin        = margin(14, 18, 12, 14)
    )
}

# ---------------- Full-width: geography ----------------
geo <- effects %>%
  filter(term == "locale_type") %>%
  mutate(
    locale = case_when(
      contrast == "Rural - City"  ~ "Rural",
      contrast == "Suburb - City" ~ "Suburb",
      contrast == "Town - City"   ~ "Town",
      TRUE ~ NA_character_
    ),
    outcome_label = factor(unname(labels_wide[outcome]),
                           levels = rev(unname(labels_wide)))
  )
if (nrow(geo) != 18 || anyNA(geo$locale) || anyNA(geo$outcome_label)) {
  stop("Expected 18 geography contrasts (3 locales x 6 outcomes). Check effects.csv.")
}
geo$locale <- factor(geo$locale, levels = c("Rural", "Suburb", "Town"))

geo_dodge <- position_dodge(width = 0.70)
p_geo <- ggplot(geo, aes(x = outcome_label, y = estimate, color = locale)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#817A7D",
             linewidth = 0.85) +
  geom_linerange(aes(ymin = conf.low, ymax = conf.high),
                 position = geo_dodge, linewidth = 1.25) +
  geom_point(position = geo_dodge, size = 4.6) +
  coord_flip() +
  scale_color_manual(values = c(Rural = POSTER_GARNET,
                                Suburb = POSTER_GOLD,
                                Town = POSTER_SLATE)) +
  scale_y_continuous(expand = expansion(mult = c(0.09, 0.09))) +
  labs(title = "Geographic differences",
       subtitle = "Adjusted differences vs. City · full sample",
       x = NULL, y = "Adjusted difference (percentage points)") +
  forest_theme(FALSE) +
  guides(color = guide_legend(nrow = 1))

ggsave(file.path(output_dir, "poster_geography.png"), p_geo,
       width = 18.98, height = 9.11, units = "in", dpi = 300, bg = POSTER_BG)

# ---------------- Half-width: numeric marginal effects ----------------
# Corresponding slides currently use 9.49 x 7.88 and 9.44 x 7.88.
make_slope_plot <- function(term_name, title_text, subtitle_text, file_name,
                            export_width, export_height = 7.88) {
  plot_data <- effects %>%
    filter(term == term_name) %>%
    mutate(outcome_label = factor(unname(labels_narrow[outcome]),
                                  levels = rev(unname(labels_narrow))))
  if (nrow(plot_data) != 6 || anyNA(plot_data$outcome_label)) {
    stop("Expected six outcomes for ", term_name, "; check effects.csv.")
  }

  p <- ggplot(plot_data, aes(x = outcome_label, y = estimate)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "#817A7D",
               linewidth = 0.85) +
    geom_linerange(aes(ymin = conf.low, ymax = conf.high),
                   color = POSTER_GARNET, linewidth = 1.3) +
    geom_point(color = POSTER_GARNET, size = 4.9) +
    coord_flip() +
    scale_y_continuous(expand = expansion(mult = c(0.10, 0.10))) +
    labs(title = title_text, subtitle = subtitle_text,
         x = NULL, y = "Marginal effect (percentage points)") +
    forest_theme(TRUE)

  ggsave(file.path(output_dir, file_name), p,
         width = export_width, height = export_height,
         units = "in", dpi = 300, bg = POSTER_BG)
  invisible(p)
}

make_slope_plot("poverty_rate", "School poverty rate",
                "Per 1-point higher poverty rate",
                "poster_poverty.png", export_width = 9.49)

make_slope_plot("academic_achievement_points_pct", "Academic achievement",
                "Per 1-point higher achievement index",
                "poster_achievement.png", export_width = 9.44)

cat("\nSaved print-size forest plots to ", output_dir,
    "\n  poster_geography.png  (18.98 x 9.11 in)",
    "\n  poster_poverty.png    (9.49 x 7.88 in)",
    "\n  poster_achievement.png (9.44 x 7.88 in)\n", sep = "")
