# ============================================================
# SCDE ECON Scholars | 13: PRINT-READABLE DESCRIPTIVE PLOTS
# ============================================================
# Run from scde-career-readiness project ROOT after generating:
#   data/processed/career_readiness_master.csv
# These plots reproduce the UNWEIGHTED summaries of 07_descriptive_trends.R.
# Export sizes match placements in the uploaded 48 x 36 PowerPoint.
# Saves to outputs/poster_figures/ beside the forest plots.
# Does not replace outputs/descriptives/ or change any source data.
# ============================================================

library(dplyr)
library(tidyr)
library(ggplot2)

input_file <- "data/processed/career_readiness_master.csv"
output_dir <- "outputs/poster_figures"
if (!file.exists(input_file)) {
  stop("Master CSV missing; run data-building scripts from the project root.")
}
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

master <- read.csv(input_file, colClasses = c(school_id = "character",
                                             academic_year = "character"))
outcomes <- c("overall_readiness", "assessment_readiness", "cte_readiness",
              "asvab_readiness", "wbl_readiness", "credential_readiness")
labels <- c(
  overall_readiness    = "Overall readiness",
  assessment_readiness = "Assessment",
  cte_readiness        = "CTE",
  asvab_readiness      = "ASVAB",
  wbl_readiness        = "Work-based learning",
  credential_readiness = "Employability credential"
)
years <- c("2022-23", "2023-24", "2024-25", "2025-26")
stopifnot(all(c("school_id", "academic_year", outcomes) %in% names(master)),
          !anyDuplicated(master[c("school_id", "academic_year")]),
          setequal(unique(master$academic_year), years))

long <- master %>%
  select(school_id, academic_year, all_of(outcomes)) %>%
  pivot_longer(all_of(outcomes), names_to = "outcome", values_to = "rate") %>%
  mutate(outcome_label = unname(labels[outcome]),
         academic_year = factor(academic_year, levels = years))

# Identical unweighted means as 07_descriptive_trends.R.
summary_stats <- long %>%
  group_by(outcome, outcome_label) %>%
  summarise(mean = mean(rate, na.rm = TRUE), .groups = "drop") %>%
  arrange(match(outcome, outcomes))
trends <- long %>%
  group_by(academic_year, outcome, outcome_label) %>%
  summarise(mean = mean(rate, na.rm = TRUE), .groups = "drop")
if (any(!is.finite(summary_stats$mean)) || any(!is.finite(trends$mean))) {
  stop("Missing valid observations for at least one outcome/year.")
}

# Same visual identity as 12_poster_forest_plots_READABLE.R.
POSTER_GARNET <- "#73000A"
POSTER_GOLD   <- "#AC7A3D"
POSTER_SLATE  <- "#607786"
POSTER_INK    <- "#262326"
POSTER_BG     <- "#F7F4F1"
POSTER_GRID   <- "#DED8D4"

outcome_colors <- c(
  "Overall readiness"       = POSTER_GARNET,
  "CTE"                     = POSTER_GOLD,
  "Assessment"              = POSTER_SLATE,
  "Work-based learning"     = "#B65362",
  "ASVAB"                   = "#557D72",
  "Employability credential" = "#786780"
)

# Readable font sizes in physical POINTS, *at the intended PPT size*.
# Caption and repetitive subtitle text are deliberately omitted.
descriptive_theme <- function(title_size = 28, axis_size = 22,
                              tick_size = 22, legend_size = 20) {
  theme_minimal(base_family = "sans", base_size = 22) +
    theme(
      plot.background    = element_rect(fill = POSTER_BG, color = NA),
      panel.background   = element_rect(fill = POSTER_BG, color = NA),
      panel.grid.major   = element_line(color = POSTER_GRID, linewidth = 0.55),
      panel.grid.minor   = element_blank(),
      plot.title         = element_text(color = POSTER_GARNET, face = "bold",
                                        size = title_size, margin = margin(b = 12)),
      plot.subtitle      = element_blank(),
      plot.caption       = element_blank(),
      axis.text          = element_text(color = POSTER_INK, size = tick_size),
      axis.title         = element_text(color = POSTER_INK, size = axis_size,
                                        margin = margin(t = 10, r = 10)),
      legend.position    = "bottom",
      legend.title       = element_blank(),
      legend.text        = element_text(color = POSTER_INK, size = legend_size),
      legend.key         = element_rect(fill = POSTER_BG, color = NA),
      legend.key.width   = grid::unit(22, "pt"),
      legend.spacing.x   = grid::unit(12, "pt"),
      plot.margin        = margin(12, 20, 14, 14)
    )
}

pct_label <- function(x) paste0(x, "%")

# ---------------- FIGURE A | AVERAGE RATES ----------------
# PowerPoint placement: 13.92 x 7.39 inches.
bar_data <- summary_stats %>%
  mutate(outcome_label = factor(outcome_label, levels = rev(unname(labels))))
x_right <- max(85, ceiling(max(summary_stats$mean) / 10) * 10 + 8)

p_means <- ggplot(bar_data, aes(x = mean, y = outcome_label, fill = outcome_label)) +
  geom_col(width = 0.69) +
  geom_text(aes(label = sprintf("%.1f%%", mean)), hjust = -0.13,
            size = 8, fontface = "bold", color = POSTER_INK) +
  scale_fill_manual(values = outcome_colors, guide = "none") +
  scale_x_continuous(limits = c(0, x_right),
                     breaks = seq(0, floor(x_right / 20) * 20, by = 20),
                     labels = pct_label, expand = expansion(mult = c(0, 0))) +
  labs(title = "Average career-readiness rates",
       x = "Average qualification rate", y = NULL) +
  descriptive_theme(title_size = 31, axis_size = 23, tick_size = 23) +
  theme(axis.text.y = element_text(size = 24),
        panel.grid.major.y = element_blank(),
        axis.title.x = element_text(margin = margin(t = 12)))

ggsave(file.path(output_dir, "poster_pathway_means.png"), p_means,
       width = 13.92, height = 7.39, units = "in", dpi = 300, bg = POSTER_BG)

# ---------------- FIGURE B | FIVE OUTCOME TRENDS ----------------
# PowerPoint placement: 9.22 x 7.03 inches.
# Two-row legend prevents legend text from reducing the data panel width.
trend_levels <- unname(labels[outcomes[outcomes != "credential_readiness"]])
trend_data <- trends %>%
  filter(outcome != "credential_readiness") %>%
  mutate(outcome_label = factor(outcome_label, levels = trend_levels))

p_trends <- ggplot(trend_data,
                  aes(x = academic_year, y = mean,
                      color = outcome_label, group = outcome_label)) +
  geom_line(linewidth = 2.05) +
  geom_point(size = 5) +
  scale_color_manual(values = outcome_colors,
                     breaks = trend_levels,
                     guide = guide_legend(nrow = 2, byrow = TRUE)) +
  scale_y_continuous(limits = c(0, 85), breaks = c(0, 20, 40, 60, 80),
                     labels = pct_label, expand = expansion(mult = c(0, 0.02))) +
  labs(title = "Career-readiness trends", x = NULL, y = NULL) +
  descriptive_theme(title_size = 28, tick_size = 22, legend_size = 19) +
  theme(panel.grid.major.x = element_blank(),
        axis.text.x = element_text(size = 21),
        legend.key.width = grid::unit(19, "pt"),
        legend.spacing.x = grid::unit(9, "pt"))

ggsave(file.path(output_dir, "poster_readiness_trends.png"), p_trends,
       width = 9.22, height = 7.03, units = "in", dpi = 300, bg = POSTER_BG)

# ---------------- FIGURE C | EMPLOYABILITY CREDENTIAL ----------------
# PowerPoint placement: 5.18 x 6.63 inches.
# Short year labels are ESSENTIAL at this narrow width; all four
# academic years are still shown in chronological order.
short_years <- c("2022-23" = "22–23", "2023-24" = "23–24",
                 "2024-25" = "24–25", "2025-26" = "25–26")
credential_data <- trends %>% filter(outcome == "credential_readiness")

p_credential <- ggplot(credential_data,
                       aes(x = academic_year, y = mean, group = 1)) +
  geom_line(linewidth = 2.15, color = outcome_colors[["Employability credential"]]) +
  geom_point(size = 5.4, color = outcome_colors[["Employability credential"]]) +
  scale_x_discrete(labels = short_years) +
  scale_y_continuous(limits = c(0, 1.5), breaks = c(0, 0.5, 1, 1.5),
                     labels = function(x) sprintf("%.1f%%", x)) +
  labs(title = "Employability credential", x = NULL, y = NULL) +
  descriptive_theme(title_size = 25, tick_size = 21) +
  theme(panel.grid.major.x = element_blank(),
        axis.text.x = element_text(size = 21),
        axis.text.y = element_text(size = 21),
        plot.margin = margin(12, 12, 14, 8))

ggsave(file.path(output_dir, "poster_credential_trend.png"), p_credential,
       width = 5.18, height = 6.63, units = "in", dpi = 300, bg = POSTER_BG)

cat("\nSaved print-size descriptive figures to ", output_dir,
    "\n  poster_pathway_means.png     (13.92 x 7.39 in)",
    "\n  poster_readiness_trends.png (9.22 x 7.03 in)",
    "\n  poster_credential_trend.png (5.18 x 6.63 in)\n", sep = "")
cat("Shared poster note: Unweighted school-year means; pathways overlap; ",
    "credential chart uses a separate 0–1.5% scale.\n", sep = "")
