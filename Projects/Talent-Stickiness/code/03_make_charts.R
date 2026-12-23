# =============================================================================
# 03_make_charts.R -- slide-ready charts (PNG, 16:9) from the tables built by 02.
#
# Input : data/saved_data/sc_tsi_tables.xlsx
# Output: data/saved_data/charts/*.png
#
# Design rules used here (so the deck looks consistent):
#   * Blue = the thing the slide is about; gray = context. Orange/aqua only when a chart
#     needs 2-3 distinct categories. Colors were checked for color-blind separation.
#   * Thin lines and bars, light solid gridlines, labels in dark/gray text (never colored text).
#   * Only the important values are labeled; the Excel tables hold every number.
# =============================================================================

# ---- Find this script's folder (works with Rscript, source(), or RStudio) ----
script_dir <- function() {
  for (i in rev(seq_len(sys.nframe()))) {
    f <- sys.frame(i)$ofile
    if (!is.null(f)) return(dirname(normalizePath(f)))
  }
  a <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(a)) return(dirname(normalizePath(sub("^--file=", "", a[1]))))
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    p <- rstudioapi::getSourceEditorContext()$path
    if (nzchar(p)) return(dirname(normalizePath(p)))
  }
  getwd()
}
CODE_DIR <- script_dir()
source(file.path(CODE_DIR, "config.R"), local = environment())

# ---- Style tokens -------------------------------------------------------------
SURFACE <- "#ffffff"
INK <- "#0b0b0b"; INK2 <- "#52514e"; MUTED <- "#898781"
GRID <- "#e1e0d9"; AXIS <- "#c3c2b7"
BLUE <- "#2a78d6"; ORANGE <- "#eb6834"; AQUA <- "#1baf7a"
CONTEXT <- "#c3c2b7"                                     # de-emphasized marks
RAMP <- c("#cde2fb", "#9ec5f4", "#6da7ec", "#3987e5", "#256abf", "#184f95", "#0d366b")
HORIZON_SHADES <- c(Y1 = "#86b6ef", Y5 = "#2a78d6", Y10 = "#104281")
SOURCE <- paste("Source: U.S. Census Bureau, Post-Secondary Employment Outcomes (PSEO), SC flows file;",
                "bachelor's graduates of SC public universities.")
TXT <- 10.5 / .pt                                        # label size (10.5 pt) in ggplot units
PM <- "\u00b1"

theme_tsi <- function(grid = "y") {
  t <- theme_minimal(base_size = 12) +
    theme(plot.background  = element_rect(fill = SURFACE, colour = NA),
          panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = GRID, linewidth = 0.4),
          axis.text        = element_text(colour = MUTED, size = 11),
          axis.title       = element_text(colour = INK2, size = 11.5),
          axis.line.x      = element_line(colour = AXIS, linewidth = 0.4),
          plot.title       = element_text(colour = INK, size = 18, face = "bold", margin = margin(b = 4)),
          plot.subtitle    = element_text(colour = INK2, size = 12.5, margin = margin(b = 14)),
          plot.caption     = element_text(colour = MUTED, size = 9, hjust = 0, lineheight = 1.15,
                                          margin = margin(t = 14)),
          plot.title.position = "plot", plot.caption.position = "plot",
          legend.title = element_blank(), legend.text = element_text(colour = INK, size = 11),
          plot.margin = margin(18, 24, 12, 18))
  if (grid == "y")    t <- t + theme(panel.grid.major.x = element_blank())
  if (grid == "x")    t <- t + theme(panel.grid.major.y = element_blank())
  if (grid == "none") t <- t + theme(panel.grid.major = element_blank())
  t
}

save_chart <- function(p, name) {
  dir.create(CHART_DIR, showWarnings = FALSE, recursive = TRUE)
  ggsave(file.path(CHART_DIR, name), p, width = 11, height = 6.19, dpi = 200, bg = SURFACE)
  message("  ", name)
}

read_sheet <- function(name) {
  tibble::as_tibble(openxlsx::read.xlsx(TABLES_FILE, sheet = name, check.names = FALSE, sep.names = " "))
}
pct  <- function(v, digits = 0) sprintf(paste0("%.", digits, "f%%"), 100 * v)
wrap_sector <- function(x) {
  x <- sub("Professional & Technical Services", "Professional, Scientific\n& Technical Services", x, fixed = TRUE)
  x
}

# =============================================================================
# Charts
# =============================================================================

# 1. SC vs Arizona, Arizona's pooled method
c1_headline <- function() {
  h <- read_sheet("T01 Headline"); f <- read_sheet("T05 Focal summary")
  foc <- filter(f, Sector == "Four focal sectors combined")
  az  <- filter(h, startsWith(Group, "Arizona"))
  pick <- function(r) c(r[["Y1 TSI"]], r[["Y5 TSI"]], r[["Y10 TSI"]])
  d <- tibble::tibble(
    series = rep(c("Arizona public universities", "SC public universities, all sectors",
                   "SC public universities, four focal sectors"), each = 3),
    x = rep(c(1, 5, 10), 3),
    y = c(pick(az), pick(h[1, ]), pick(foc)))
  cols <- c("Arizona public universities" = MUTED, "SC public universities, all sectors" = BLUE,
            "SC public universities, four focal sectors" = ORANGE)
  ends <- filter(d, x == 10); starts <- filter(d, x == 1)
  p <- ggplot(d, aes(x, y, colour = series, fill = series)) +
    geom_line(linewidth = 1.1, lineend = "round") +
    geom_point(shape = 21, colour = SURFACE, size = 3.6, stroke = 1.2) +
    geom_text(data = ends, aes(label = paste0(series, "  ", pct(y))), hjust = 0, nudge_x = 0.45,
              colour = INK, size = TXT) +
    geom_text(data = starts, aes(label = pct(y)), hjust = 1, nudge_x = -0.45, colour = INK2, size = TXT) +
    scale_colour_manual(values = cols, guide = "none") + scale_fill_manual(values = cols, guide = "none") +
    scale_x_continuous(breaks = c(1, 5, 10), labels = c("1 year", "5 years", "10 years"),
                       limits = c(-0.8, 17.5), expand = c(0, 0)) +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0.35, 0.8)) +
    labs(title = "Share of employed graduates working in their home state",
         subtitle = "Bachelor's graduates, cohorts pooled (the Arizona report's method)",
         x = "Years after graduation", y = NULL,
         caption = paste0(SOURCE, "\nArizona: published figures, PSEO Coalition / ASU Talent Stickiness report (2026).")) +
    theme_tsi("y")
  save_chart(p, "01_headline_sc_vs_arizona.png")
}

# 2. Dot plot: Y1, Y5, Y10 for each focal sector, same graduates
c2_focal_sectors <- function() {
  f <- read_sheet("T05 Focal summary")
  rows <- c(unname(NAICS[FOCAL_SECTORS]), "All other sectors")
  d <- f %>% filter(Sector %in% rows) %>%
    select(Sector, Y1 = `Same grads Y1 TSI`, Y5 = `Same grads Y5 TSI`, Y10 = `Same grads Y10 TSI`) %>%
    tidyr::pivot_longer(-Sector, names_to = "horizon", values_to = "v") %>%
    mutate(row = factor(wrap_sector(Sector), levels = rev(wrap_sector(rows))),
           horizon = factor(horizon, levels = c("Y1", "Y5", "Y10")))
  span <- d %>% group_by(row) %>% summarise(lo = min(v), hi = max(v))
  # (the divider line is added after the dots so the y axis is set up as categories first)
  p <- ggplot(d, aes(v, row)) +
    geom_segment(data = span, aes(x = lo, xend = hi, y = row, yend = row), colour = GRID, linewidth = 1.6) +
    geom_point(aes(fill = horizon), shape = 21, colour = SURFACE, size = 4.4, stroke = 1.2) +
    geom_hline(yintercept = 1.5, colour = AXIS, linewidth = 0.4) +
    geom_text(data = filter(d, horizon == "Y1"), aes(label = pct(v)), hjust = 0, nudge_x = 0.006,
              colour = INK2, size = TXT) +
    geom_text(data = filter(d, horizon == "Y10"), aes(label = pct(v)), hjust = 1, nudge_x = -0.006,
              colour = INK, size = TXT) +
    scale_fill_manual(values = HORIZON_SHADES, labels = c("1 year", "5 years", "10 years")) +
    scale_x_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0.3, 0.75),
                       breaks = seq(0.3, 0.75, 0.05)) +
    labs(title = "The four focal sectors keep fewer graduates than the rest of the economy",
         subtitle = "Share of employed graduates working in SC, same graduates (2001-2012 cohorts)",
         x = NULL, y = NULL, caption = SOURCE) +
    theme_tsi("x") +
    theme(axis.text.y = element_text(colour = INK, size = 12), legend.position = "top",
          axis.line.x = element_line(colour = AXIS, linewidth = 0.4))
  save_chart(p, "02_focal_sectors_same_graduates.png")
}

# 3. Y1 TSI by cohort: four focal sectors vs all sectors
c3_cohort_trend <- function() {
  t <- read_sheet("T07 Focal x cohort") %>% filter(Sector %in% c("All sectors", "Four focal sectors combined"))
  cohorts <- sort(unique(t$Cohort))
  d <- t %>% mutate(x = match(Cohort, cohorts), y = `Y1 TSI`,
                    name = ifelse(Sector == "All sectors", "All sectors", "Four focal sectors"))
  cols <- c("All sectors" = MUTED, "Four focal sectors" = BLUE)
  p <- ggplot(d, aes(x, y, colour = name, fill = name)) +
    geom_line(linewidth = 1.2, lineend = "round") +
    geom_point(shape = 21, colour = SURFACE, size = 3.4, stroke = 1.2) +
    geom_text(data = filter(d, x == max(x)), aes(label = paste0(name, "  ", pct(y))), hjust = 0,
              nudge_x = 0.12, colour = INK, size = TXT) +
    geom_text(data = filter(d, x == 1), aes(label = pct(y)), hjust = 1, nudge_x = -0.12,
              colour = INK2, size = TXT) +
    scale_colour_manual(values = cols, guide = "none") + scale_fill_manual(values = cols, guide = "none") +
    scale_x_continuous(breaks = seq_along(cohorts), labels = cohorts,
                       limits = c(0.4, length(cohorts) + 2.2), expand = c(0, 0)) +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0.35, 0.72)) +
    labs(title = "Recent graduates are less likely to start their careers in SC",
         subtitle = "Share of employed graduates working in SC one year after graduation, by graduation cohort",
         x = "Graduation cohort", y = NULL, caption = SOURCE) +
    theme_tsi("y")
  save_chart(p, "03_cohort_trend_y1.png")
}

# 4. Y1 TSI by institution and cohort, USC Columbia highlighted
c4_institution_trend <- function() {
  g  <- read_sheet("T03b Inst x cohort")
  cf <- read_sheet("T03c Cohort decline by inst")
  share <- cf$`Share of the public decline explained`[cf$Institution == "USC Columbia"]
  cohorts <- names(g)[grepl("^\\d{4}-\\d{4}$", names(g))]
  d <- g %>% rename(inst = 1) %>% select(inst, all_of(cohorts)) %>%
    tidyr::pivot_longer(-inst, names_to = "cohort", values_to = "y") %>%
    mutate(x = match(cohort, cohorts))
  hi <- c("USC Columbia" = BLUE, "All public universities" = INK2)
  dh <- filter(d, inst %in% names(hi), !is.na(y))
  p <- ggplot() +
    geom_line(data = filter(d, !inst %in% names(hi), !is.na(y)), aes(x, y, group = inst),
              colour = CONTEXT, linewidth = 0.55) +
    geom_line(data = dh, aes(x, y, colour = inst), linewidth = 1.2, lineend = "round") +
    geom_point(data = dh, aes(x, y, fill = inst), shape = 21, colour = SURFACE, size = 3.3, stroke = 1.2) +
    geom_text(data = filter(dh, x == max(x)), aes(x, y, label = paste0(inst, "  ", pct(y))), hjust = 0,
              nudge_x = 0.12, colour = INK, size = TXT) +
    geom_text(data = filter(dh, x == 1), aes(x, y, label = pct(y)), hjust = 1, nudge_x = -0.12,
              colour = INK2, size = TXT) +
    annotate("segment", x = 0.55, xend = 0.85, y = 0.37, yend = 0.37, colour = CONTEXT, linewidth = 0.55) +
    annotate("text", x = 0.92, y = 0.37, label = "Other public universities", hjust = 0, colour = INK, size = TXT) +
    scale_colour_manual(values = hi, guide = "none") + scale_fill_manual(values = hi, guide = "none") +
    scale_x_continuous(breaks = seq_along(cohorts), labels = cohorts,
                       limits = c(0.4, length(cohorts) + 2.4), expand = c(0, 0)) +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0.35, 0.92)) +
    labs(title = sprintf("USC Columbia accounts for about %s of the drop since %s graduates",
                         pct(share), sub("^(\\d{4})-\\d{2}(\\d{2})$", "\\1-\\2", cohorts[1])),
         subtitle = "Share of employed graduates working in SC one year after graduation, by institution and cohort",
         x = "Graduation cohort", y = NULL, caption = SOURCE) +
    theme_tsi("y")
  save_chart(p, "04_institution_cohort_trend.png")
}

# 5. Heatmap: focal sectors x public universities at Y5
c5_heatmap <- function() {
  heat <- read_sheet("T06b Heatmap Y5"); counts <- read_sheet("T06c Heatmap Y5 counts")
  sectors <- setdiff(names(heat), "Institution")
  lab <- function(s) {
    s <- sub("Professional & Technical Services", "Professional &\nTechnical Services", s, fixed = TRUE)
    s <- sub("Management of Companies", "Management of\nCompanies", s, fixed = TRUE)
    sub("Finance & Insurance", "Finance &\nInsurance", s, fixed = TRUE)
  }
  long <- function(x, name) tidyr::pivot_longer(x, -Institution, names_to = "Sector", values_to = name)
  d <- inner_join(long(heat, "v"), long(counts, "n"), by = c("Institution", "Sector")) %>%
    mutate(Institution = factor(Institution, levels = rev(heat$Institution)),
           Sector = factor(lab(Sector), levels = lab(sectors)),
           label = ifelse(is.na(v), paste0("n=", n), pct(v)),
           txt = ifelse(is.na(v), MUTED, ifelse(v > 0.55, "white", INK)))
  p <- ggplot(d, aes(Sector, Institution)) +
    geom_tile(aes(fill = v), colour = SURFACE, linewidth = 1.2) +
    geom_text(aes(label = label, colour = txt), size = TXT) +
    scale_colour_identity() +
    scale_fill_gradientn(colours = RAMP, limits = c(0.3, 0.8), oob = scales::squish,
                         na.value = "#f0efec", labels = scales::percent_format(accuracy = 1)) +
    scale_x_discrete(position = "top") +
    guides(fill = guide_colourbar(barheight = grid::unit(16, "lines"), barwidth = grid::unit(0.8, "lines"))) +
    labs(title = "Retention in the focal sectors, by public university",
         subtitle = sprintf("Share of employed graduates working in SC five years after graduation (blank = fewer than %d graduates)", MIN_N),
         x = NULL, y = NULL, caption = SOURCE) +
    theme_tsi("none") +
    theme(axis.text.x = element_text(colour = INK, size = 11), axis.text.y = element_text(colour = INK, size = 11),
          axis.line.x = element_blank())
  save_chart(p, "05_heatmap_focal_by_institution_y5.png")
}

# 6. Scatter: DEW projected growth vs Y5 TSI, all sectors with a projection
c6_tsi_vs_growth <- function() {
  s <- read_sheet("T04 All sectors") %>% filter(!is.na(`DEW growth 2024-34`)) %>%
    mutate(focal = !is.na(`Focal sector`) & `Focal sector` == "Yes",
           group = ifelse(focal, "Focal sectors", "Other sectors"))
  allsec <- filter(read_sheet("T05 Focal summary"), Sector == "All sectors")
  avg_tsi <- allsec$`Y5 TSI`; avg_growth <- allsec$`DEW growth 2024-34`
  # Label offsets in points (x, y), converted to data units for this chart's scale
  off <- tibble::tribble(~NAICS, ~dx, ~dy, ~hj,
                         "54", -16, -22, 1, "51", 12, 6, 0, "52", -14, -14, 1, "55", -12, -4, 1,
                         "62", -18, 18, 1, "61", 14, 6, 0, "31-33", -12, 12, 1, "22", 10, 0, 0)
  lab <- inner_join(s, off, by = "NAICS") %>%
    mutate(lx = `DEW growth 2024-34` + dx * 0.00029, ly = `Y5 TSI` + dy * 0.0023)
  p <- ggplot(s, aes(`DEW growth 2024-34`, `Y5 TSI`)) +
    geom_vline(xintercept = avg_growth, colour = AXIS, linewidth = 0.5) +
    geom_hline(yintercept = avg_tsi, colour = AXIS, linewidth = 0.5) +
    geom_point(aes(size = `Y5 employed`, fill = group), shape = 21, colour = SURFACE, stroke = 1) +
    geom_text(data = filter(lab, focal), aes(lx, ly, label = Sector, hjust = hj), colour = INK,
              fontface = "bold", size = TXT) +
    geom_text(data = filter(lab, !focal), aes(lx, ly, label = Sector, hjust = hj), colour = INK2, size = TXT) +
    annotate("text", x = avg_growth, y = 0.845, label = sprintf("  All sectors: %s growth", pct(avg_growth, 1)),
             hjust = 0, colour = MUTED, size = 9 / .pt) +
    annotate("text", x = -0.035, y = avg_tsi + 0.012, label = sprintf("All sectors: %s in SC", pct(avg_tsi)),
             hjust = 0, colour = MUTED, size = 9 / .pt) +
    annotate("text", x = 0.143, y = 0.215, label = "Faster growth than average,\nless sticky than average",
             hjust = 1, vjust = 0, colour = MUTED, size = TXT, lineheight = 0.95) +
    scale_fill_manual(values = c("Other sectors" = CONTEXT, "Focal sectors" = BLUE),
                      breaks = c("Other sectors", "Focal sectors")) +
    scale_size(range = c(2.2, 13), guide = "none") +
    guides(fill = guide_legend(override.aes = list(size = 4.5))) +
    scale_x_continuous(labels = scales::percent_format(accuracy = 1), breaks = seq(-0.04, 0.14, 0.02),
                       limits = c(-0.045, 0.145), expand = c(0, 0)) +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0.2, 0.86)) +
    labs(title = "Growing sectors are not the ones that keep graduates",
         subtitle = "Each dot is a sector. Dot size = graduates employed in it five years out.",
         x = "DEW projected employment growth, 2024-2034", y = "Employed graduates working in SC at 5 years",
         caption = paste0(SOURCE, "\nProjections: SC DEW, S.C. Industry Employment Projections 2024-2034.")) +
    theme_tsi("both") +
    theme(legend.position = "top", legend.justification = "left")
  save_chart(p, "06_retention_vs_projected_growth.png")
}

# 7. Where graduates work: SC, rest of South Atlantic, outside
c7_destinations <- function(horizon = "Y5") {
  w <- read_sheet("T08b Destinations wide") %>% filter(Horizon == horizon)
  rows <- c(unname(NAICS[FOCAL_SECTORS]), "All sectors")
  dests <- c("South Carolina", "Rest of South Atlantic", "Outside South Atlantic")
  d <- w %>% filter(Sector %in% rows) %>% select(Sector, all_of(dests)) %>%
    tidyr::pivot_longer(-Sector, names_to = "dest", values_to = "share") %>%
    mutate(row = factor(wrap_sector(Sector), levels = rev(wrap_sector(rows))),
           dest = factor(dest, levels = dests),
           label = ifelse(share >= 0.06, pct(share), ""),
           txt = ifelse(dest == "South Carolina", "white", INK))
  years <- c(Y1 = "one year", Y5 = "five years", Y10 = "ten years")[[horizon]]
  p <- ggplot(d, aes(share, row, fill = dest)) +
    geom_col(position = position_stack(reverse = TRUE), width = 0.56, colour = SURFACE, linewidth = 0.8) +
    # group = dest keeps each label stacked with its own bar segment
    geom_text(aes(label = label, colour = txt, group = dest),
              position = position_stack(vjust = 0.5, reverse = TRUE), size = TXT) +
    scale_colour_identity() +
    scale_fill_manual(values = c("South Carolina" = BLUE, "Rest of South Atlantic" = ORANGE,
                                 "Outside South Atlantic" = AQUA)) +
    scale_x_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1.0001), expand = c(0, 0)) +
    labs(title = sprintf("Where graduates in the focal sectors work %s out", years),
         subtitle = "Share of employed graduates. Rest of South Atlantic = NC, GA, VA, FL, MD, DE, DC, WV (public data cannot split by state)",
         x = NULL, y = NULL, caption = SOURCE) +
    theme_tsi("x") +
    theme(axis.text.y = element_text(colour = INK, size = 12), legend.position = "top")
  save_chart(p, sprintf("07_destinations_%s.png", tolower(horizon)))
}

# 8. Graduates entering the focal sectors each year vs projected job growth
c8_pipeline <- function() {
  p_ <- read_sheet("T12 Pipeline") %>% filter(!is.na(`Focal sector`), `Focal sector` == "Yes")
  sc_col  <- grep("^Public grads employed in SC", names(p_), value = TRUE)
  any_col <- grep("^Public grads employed anywhere", names(p_), value = TRUE)
  cohort  <- sub(".*\\((\\d{4}-\\d{4}),.*", "\\1", sc_col)
  rows <- unname(NAICS[FOCAL_SECTORS])
  base <- p_ %>% transmute(Sector, stay = .data[[sc_col]], leave = .data[[any_col]] - .data[[sc_col]],
                           jobs = `DEW projected net new jobs per year (2024-34)`) %>%
    mutate(row = factor(wrap_sector(Sector), levels = rev(wrap_sector(rows))))
  bars <- base %>% tidyr::pivot_longer(c(stay, leave), names_to = "part", values_to = "n") %>%
    mutate(part = factor(ifelse(part == "stay", "Graduates starting in SC", "Graduates starting outside SC"),
                         levels = c("Graduates starting in SC", "Graduates starting outside SC")))
  xmax <- max(base$stay + base$leave, base$jobs) * 1.45
  p <- ggplot() +
    geom_col(data = bars, aes(n, row, fill = part), position = position_stack(reverse = TRUE),
             width = 0.5, colour = SURFACE, linewidth = 0.8) +
    geom_point(data = base, aes(jobs, row, shape = "DEW projected new SC jobs per year"),
               fill = INK, colour = SURFACE, size = 3.8, stroke = 0.9) +
    geom_text(data = base, aes(stay / 2, row, label = scales::comma(stay)), colour = "white", size = TXT) +
    geom_text(data = base, aes(pmax(stay + leave, jobs), row,
                               label = sprintf("  %s graduates, %s new jobs", scales::comma(stay + leave),
                                               scales::comma(jobs))),
              hjust = 0, colour = INK2, size = TXT) +
    scale_fill_manual(values = c("Graduates starting in SC" = BLUE, "Graduates starting outside SC" = ORANGE)) +
    scale_shape_manual(values = c("DEW projected new SC jobs per year" = 23)) +
    scale_x_continuous(labels = scales::comma, limits = c(0, xmax), expand = c(0, 0)) +
    labs(title = "Graduates entering the focal sectors each year vs. projected job growth",
         subtitle = sprintf("Per graduation year, %s graduates one year out; DEW projected net new jobs per year, 2024-2034", cohort),
         x = "People per year", y = NULL,
         caption = paste0(SOURCE, "\nProjections: SC DEW 2024-2034. Net new jobs exclude openings from ",
                          "retirements and turnover, which are usually larger.")) +
    theme_tsi("x") +
    theme(axis.text.y = element_text(colour = INK, size = 12), legend.position = "top")
  save_chart(p, "08_pipeline_vs_job_growth.png")
}

# =============================================================================
# Main
# =============================================================================
message("Saving charts to ", CHART_DIR)
c1_headline()
c2_focal_sectors()
c3_cohort_trend()
c4_institution_trend()
c5_heatmap()
c6_tsi_vs_growth()
c7_destinations("Y5")
c7_destinations("Y10")
c8_pipeline()
