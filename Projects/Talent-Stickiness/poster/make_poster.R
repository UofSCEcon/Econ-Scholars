# =============================================================================
# make_poster.R -- 48" x 36" tri-fold research poster for the SC Talent
# Stickiness Project, drawn entirely in R at full size (vector PDF).
#
# Input : ../saved_data/sc_tsi_tables.xlsx and ../saved_data/pseof_sc_bachelors_prepared.csv
#         (run ../code/run_all.R first). Every number on the poster is read from these
#         files; nothing is typed in by hand except the Arizona benchmark (config.R) and
#         the other-state stay-rate gaps (05_out_of_state.R), both sourced.
# Output: poster/sc_talent_stickiness_poster.pdf   print file
#         poster/poster_preview.png                 quick-look preview
#         poster/poster_fold_check.png              preview with the fold keep-out zones shaded
#         poster/charts/*.pdf, *.png                each poster chart at its exact poster size
#
# LAYOUT RULES (checked automatically; the script stops if one is broken)
#   * Board 48 x 36 in, folding at 12 and 36 in. Nothing is drawn within FOLD_CLEAR
#     inches of either fold, and nothing within MARGIN of the board edge.
#   * Every block of text is measured before it is placed. If a panel's content
#     would run past the bottom margin, the script stops and says which panel.
# =============================================================================

# ---- Find this script's folder and load the project settings ------------------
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
POSTER_DIR <- script_dir()
CODE_DIR   <- file.path(dirname(POSTER_DIR), "code")
source(file.path(CODE_DIR, "config.R"), local = environment())

# Poster-only packages (installed the first time, like config.R does)
POSTER_PACKAGES <- c("gridtext", "systemfonts", "png", "pdftools")
poster_missing <- not_loadable(POSTER_PACKAGES)          # helper defined in config.R
if (length(poster_missing)) {
  lib <- .libPaths()[1]
  if (file.access(lib, 2) != 0) {                         # main library not writable -> personal one
    lib <- Sys.getenv("R_LIBS_USER"); dir.create(lib, recursive = TRUE, showWarnings = FALSE)
    .libPaths(c(lib, .libPaths()))
  }
  message("Installing (one time): ", paste(poster_missing, collapse = ", "))
  install.packages(poster_missing, lib = lib, dependencies = TRUE, repos = "https://cloud.r-project.org")
  if (length(not_loadable(POSTER_PACKAGES))) stop("Could not install: ", paste(not_loadable(POSTER_PACKAGES), collapse = ", "))
}
suppressPackageStartupMessages({ library(grid); library(gridtext) })
invisible(suppressWarnings(Sys.setlocale("LC_CTYPE", "en_US.UTF-8")))   # arrows and dashes in text

# =============================================================================
# 1. SETTINGS
# =============================================================================
W <- 48; H <- 36                       # board, inches
FOLDS <- c(12, 36)                     # fold lines, inches from the left edge
FOLD_CLEAR <- 0.80                     # clear space on each side of a fold (ink measures >= 0.75 after anti-aliasing)
MARGIN <- 0.65                         # clear space at the board edge (ink measures >= 0.6)
PANEL <- list(left   = c(MARGIN, FOLDS[1] - FOLD_CLEAR),
              center = c(FOLDS[1] + FOLD_CLEAR, FOLDS[2] - FOLD_CLEAR),
              right  = c(FOLDS[2] + FOLD_CLEAR, W - MARGIN))
BANNER_TOP <- MARGIN; BANNER_H <- 4.3
BODY_TOP <- BANNER_TOP + BANNER_H + 0.55
BODY_BOTTOM <- H - MARGIN

# Fonts: Inter (free, rsms.me/inter) if installed, otherwise Arial / the system sans
fams <- unique(systemfonts::system_fonts()$family)
FONT <- if ("Inter" %in% fams) "Inter" else if ("Arial" %in% fams) "Arial" else "sans"

# Colours: USC garnet and its ordinal ramp; charcoal text; warm grays for context
GARNET <- "#73000A"; G_LIGHT <- "#C98A90"; G_MID <- "#9E2A35"; G_DARK <- "#5A0008"
INK <- "#222222"; INK2 <- "#4A4643"; MUTED <- "#7A746F"; CONTEXT <- "#C4BEB9"
GRIDC <- "#E4DEDA"; CARD <- "#F6F2F0"; PAPER <- "#FFFFFF"; TINT <- "#F2E3E4"

# Type sizes (points), chosen for reading at 4-6 feet
PT <- list(title = 96, subtitle = 34, byline = 28, banner_big = 40, banner = 24,
           section = 50, card_head = 34, body = 27, small = 22, kpi = 74, kpi_label = 23,
           chart = 22, chart_small = 20)

# =============================================================================
# 2. NUMBERS (read from the project outputs)
# =============================================================================
sheet <- function(name) tibble::as_tibble(openxlsx::read.xlsx(TABLES_FILE, sheet = name, check.names = FALSE, sep.names = " "))
col_like <- function(df, pattern) df[[grep(pattern, names(df))[1]]]
pc  <- function(x, d = 0) paste0(formatC(100 * x, format = "f", digits = d), "%")
num <- function(x) format(round(x), big.mark = ",", trim = TRUE)

t01 <- sheet("T01 Headline"); t03b <- sheet("T03b Inst x cohort"); t03c <- sheet("T03c Cohort decline by inst")
t05 <- sheet("T05 Focal summary"); t07 <- sheet("T07 Focal x cohort"); t08 <- sheet("T08b Destinations wide")
t12 <- sheet("T12 Pipeline"); e01 <- sheet("E01 Earnings by inst"); e04 <- sheet("E04 Earnings-weighted TSI")
o02 <- sheet("O02 Panel"); o03 <- sheet("O03 Regressions")
o04 <- sheet("O04 Leave one school out"); o05 <- sheet("O05 USC counterfactual")

pooled <- t01[1, ]; same <- t01[2, ]
foc_same <- filter(t05, Sector == "Four focal sectors combined"); oth_same <- filter(t05, Sector == "All other sectors")
covered_y1 <- col_like(t01, "^Y1 share of grads with a covered job")[1]
usc_cf <- filter(t03c, Institution == "USC Columbia")
usc_share_decline <- usc_cf$`Share of the public decline explained`
public_cf <- usc_cf[[grep("if this school kept", names(usc_cf))]]
coh_all <- filter(t07, Sector == "All sectors"); coh_foc <- filter(t07, Sector == "Four focal sectors combined")
mgmt_y5 <- filter(t08, Horizon == "Y5", Sector == "Management of Companies")
pst <- filter(t12, NAICS == "54")
pst_any <- col_like(pst, "^Public grads employed anywhere"); pst_sc <- col_like(pst, "^Public grads employed in SC")
pst_jobs <- pst$`DEW projected net new jobs per year (2024-34)`
pipeline_cohort <- sub(".*\\((\\d{4}-\\d{4}),.*", "\\1", grep("^Public grads employed in SC", names(t12), value = TRUE))
w10 <- filter(e04, Horizon == "Y10"); w5 <- filter(e04, Horizon == "Y5")
pay_gap_lo <- min(e04$`Implied pay gap, elsewhere vs SC (%)`); pay_gap_hi <- max(e04$`Implied pay gap, elsewhere vs SC (%)`)
r_school_y5 <- w5$`Correlation of TSI and median earnings, 12 schools`
main <- filter(o03, Specification == "Main")
no_usc <- filter(o04, `School dropped` == "USC Columbia")
cf <- function(pattern) o05[grep(pattern, o05$Estimate)[1], ]
cf_reg <- cf("^Regression without USC \\(out"); cf_cal_lo <- cf("^Calibrated.*Oklahoma")
usc_panel <- filter(o02, Institution == "USC Columbia")
dew_pst_growth <- with(filter(DEW_PROJECTIONS, industry == "54"), dew_proj_2034 / dew_base_2024 - 1)

# Share of employed SC bachelor's graduates who come from the 12 public universities (Y1)
prep <- readr::read_csv(PREPARED_FILE, col_types = readr::cols(.default = "c"))
public_share <- {
  inst <- dplyr::filter(prep, agg_level_pseo == as.character(AGG[["inst"]]), inst_level == "I")
  st   <- dplyr::filter(prep, agg_level_pseo == as.character(AGG[["state"]]), inst_level == "S")
  sum(as.numeric(inst$y1_grads_emp), na.rm = TRUE) / sum(as.numeric(st$y1_grads_emp))
}
n_public <- sum(!is.na(sheet("T02 Institutions")$`Y1 TSI`)) - 1   # minus the total row
grads_y1 <- pooled$`Y1 employed`
same_years  <- same$Cohorts                                               # e.g. "2001-2012"
y1_years    <- sub("^Y1: (\\d{4}-\\d{4}).*$", "\\1", pooled$Cohorts)     # e.g. "2001-2021"
ipeds_years <- range(as.integer(grep("^\\d{4}$", names(sheet("O01 OOS share by entry year")), value = TRUE)))
n_cells     <- nrow(o02)
dest_foc_y5 <- filter(t08, Horizon == "Y5", Sector == "Four focal sectors combined")
leavers_sa  <- dest_foc_y5$`Rest of South Atlantic` / (1 - dest_foc_y5$`South Carolina`)   # share of leavers
grad_years <- range(as.integer(substr(unique(coh_all$Cohort), 1, 4)))
GLANCE <- list(c(as.character(n_public), "public universities"),
               c(num(grads_y1), "graduates tracked into jobs"),
               c(as.character(grad_years[2] + 2 - grad_years[1] + 1), sprintf("graduating classes (%d-%d)", grad_years[1], grad_years[2] + 2)))

# Number checks that the poster text relies on
stopifnot(abs(usc_panel$`OOS share of entering freshmen`[1] - cf_reg$`USC OOS share, first cohort`) < 1e-9,
          n_public == 12, all(e04$`Weighted minus ordinary (pct pts)` < 0),
          grepl("^\\d{4}-\\d{4}$", same_years), grepl("^\\d{4}-\\d{4}$", y1_years),
          abs(dest_foc_y5$`South Carolina` + dest_foc_y5$`Rest of South Atlantic` + dest_foc_y5$`Outside South Atlantic` - 1) < 1e-6)

# =============================================================================
# 3. DRAWING TOOLKIT (inches, measured from the TOP-LEFT corner of the board)
# =============================================================================
placed <- list()                                    # every element's box, for the checks
SLACK <- list()                                     # spare space above the bottom margin, per panel
DRAW <- TRUE                                        # FALSE while a card measures its content
CHART_QUEUE <- list()                               # charts to save on their own afterwards
register <- function(x, y, w, h, what) if (DRAW) placed[[length(placed) + 1]] <<- list(x0 = x, x1 = x + w, y0 = y, y1 = y + h, what = what)
gy <- function(y) unit(H - y, "in")                 # top-based y -> grid y
uin <- function(v) unit(v, "in")

rect_at <- function(x, y, w, h, fill, col = NA, r = 0.18, lwd = 0, what = "card") {
  if (DRAW) grid.roundrect(uin(x), gy(y), uin(w), uin(h), r = uin(r), just = c("left", "top"),
                           gp = gpar(fill = fill, col = col, lwd = lwd))
  register(x, y, w, h, what)
}

tb <- function(text, x, y, w, size = PT$body, col = INK, face = "plain", lh = 1.28, halign = 0) {
  text <- gsub("(\\d{4})-(\\d{4})", "\\1\u2013\\2", text)       # year ranges take an en dash
  text <- gsub("\\bvs\\b(?!\\.)", "vs.", text, perl = TRUE)        # "vs" -> "vs."
  textbox_grob(text, x = uin(x), y = gy(y), width = uin(w), hjust = 0, vjust = 1, halign = halign,
               gp = gpar(fontsize = size, col = col, fontfamily = FONT, fontface = face, lineheight = lh),
               padding = unit(0, "pt"), margin = unit(0, "pt"), box_gp = gpar(col = NA, fill = NA))
}
text_h <- function(g) convertHeight(grobHeight(g), "in", valueOnly = TRUE)

# Draw wrapped text; returns the y just below it
put_text <- function(text, x, y, w, ..., what = "text") {
  g <- tb(text, x, y, w, ...); h <- text_h(g); if (DRAW) grid.draw(g); register(x, y, w, h, what); y + h
}

# Bulleted list with hanging indent; returns the y below the last item
put_bullets <- function(items, x, y, w, size = PT$body, gap = 0.16, bullet_col = GARNET, ...) {
  ind <- size / 72 * 0.95
  for (it in items) {
    if (DRAW) grid.circle(uin(x + ind * 0.32), gy(y + size / 72 * 0.43), r = uin(size / 72 * 0.13),
                          gp = gpar(fill = bullet_col, col = NA))
    y <- put_text(it, x + ind, y, w - ind, size = size, ...) + gap
  }
  y - gap
}

# Numbered section header: garnet badge + question + thin rule; returns y below
section_header <- function(n, title, x, y, w) {
  d <- 1.05
  grid.circle(uin(x + d / 2), gy(y + d / 2), r = uin(d / 2), gp = gpar(fill = GARNET, col = NA))
  grid.text(n, uin(x + d / 2), gy(y + d / 2), gp = gpar(fontsize = 44, fontface = "bold", col = "white", fontfamily = FONT))
  grid.text(title, uin(x + d + 0.3), gy(y + d / 2), just = c("left", "centre"),
            gp = gpar(fontsize = PT$section, fontface = "bold", col = INK, fontfamily = FONT))
  grid.lines(uin(c(x, x + w)), gy(rep(y + d + 0.22, 2)), gp = gpar(col = GARNET, lwd = 3))
  register(x, y, w, d + 0.25, paste("header", n))
  y + d + 0.55
}

# Card: light panel with a bold heading. `body` is a function(x, y, w) that draws the
# content and returns the y it reached. The content is first measured without drawing,
# so the card can be drawn behind it at exactly the right height.
card <- function(title, x, y, w, body, pad = 0.38, fill = CARD, head_col = GARNET, min_h = 0, border = NA) {
  inner_x <- x + pad; inner_w <- w - 2 * pad
  measure <- function() {                             # run the content without drawing it
    DRAW <<- FALSE; on.exit(DRAW <<- TRUE)
    y1 <- if (is.null(title)) y + pad else y + pad + text_h(tb(title, inner_x, y + pad, inner_w, size = PT$card_head, face = "bold")) + 0.22
    body(inner_x, y1, inner_w)
  }
  h <- max(measure() + pad - y, min_h)
  rect_at(x, y, w, h, fill = fill, col = border, lwd = if (is.na(border)) 0 else 2.5)
  yy <- y + pad
  if (!is.null(title)) yy <- put_text(title, inner_x, yy, inner_w, size = PT$card_head, col = head_col, face = "bold") + 0.22
  body(inner_x, yy, inner_w)
  y + h
}

# Legend row drawn with grid (exact position, wraps if needed); returns the y below it
put_legend <- function(items, x, y, w, size = PT$chart_small + 1) {
  key <- size / 72 * 0.75; gap_in <- 0.35; line_h <- size / 72 * 1.5
  sw <- function(s) convertWidth(grobWidth(textGrob(s, gp = gpar(fontsize = size, fontfamily = FONT))), "in", valueOnly = TRUE)
  cx <- x; cy <- y
  for (it in items) {
    iw <- key + 0.12 + sw(it$label)
    if (cx + iw > x + w + 1e-6) { cx <- x; cy <- cy + line_h }
    mid <- cy + line_h / 2
    if (DRAW) {
      if (it$shape == "square") grid.rect(uin(cx), gy(mid), uin(key), uin(key), just = c("left", "centre"), gp = gpar(fill = it$fill, col = NA))
      else grid.polygon(uin(cx + key / 2 + c(0, key / 2, 0, -key / 2) * 1.15), gy(mid + c(-key / 2, 0, key / 2, 0) * 1.15),
                        gp = gpar(fill = it$fill, col = NA))
      grid.text(it$label, uin(cx + key + 0.12), gy(mid), just = c("left", "centre"),
                gp = gpar(fontsize = size, fontfamily = FONT, col = INK))
    }
    register(cx, cy, iw, line_h, "legend item")
    cx <- cx + iw + gap_in
  }
  cy + line_h
}

# ggplot drawn into an exact slot (also saved alone as PDF and PNG at that size)
put_plot <- function(p, x, y, w, h, name) {
  if (DRAW) {
    print(p, vp = viewport(x = uin(x), y = gy(y), width = uin(w), height = uin(h), just = c("left", "top")))
    CHART_QUEUE[[name]] <<- list(p = p, w = w, h = h)
  }
  register(x, y, w, h, paste("chart", name))
  y + h
}

# =============================================================================
# 4. POSTER CHARTS (garnet palette; sizes in points match the printed size)
# =============================================================================
TXT <- PT$chart / .pt
theme_poster <- function(grid = "y") {
  t <- theme_minimal(base_size = PT$chart, base_family = FONT) +
    theme(plot.background = element_rect(fill = CARD, colour = NA), panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = GRIDC, linewidth = 0.7),
          axis.text = element_text(colour = MUTED, size = PT$chart), axis.title = element_text(colour = INK2, size = PT$chart),
          axis.line.x = element_line(colour = CONTEXT, linewidth = 0.7), legend.title = element_blank(),
          legend.text = element_text(colour = INK, size = PT$chart), plot.margin = margin(8, 14, 6, 6))
  if (grid == "y") t <- t + theme(panel.grid.major.x = element_blank())
  if (grid == "x") t <- t + theme(panel.grid.major.y = element_blank())
  t
}
pct_axis <- scales::percent_format(accuracy = 1)
COHORT_AXIS <- "Graduation cohort (first year of each 3-year class)"

# A. SC vs Arizona at 1, 5, 10 years (pooled, Arizona's method)
chart_headline <- function() {
  foc <- filter(t05, Sector == "Four focal sectors combined")
  az <- filter(t01, startsWith(Group, "Arizona"))
  pick <- function(r) c(r[["Y1 TSI"]], r[["Y5 TSI"]], r[["Y10 TSI"]])
  lev <- c("Arizona", "SC, all sectors", "SC, focal sectors")
  d <- tibble::tibble(s = factor(rep(lev, each = 3), levels = lev), x = rep(c(1, 5, 10), 3),
                      y = c(pick(az), pick(pooled), pick(foc)))
  cols <- c("Arizona" = CONTEXT, "SC, all sectors" = GARNET, "SC, focal sectors" = G_LIGHT)
  ggplot(d, aes(x, y, colour = s)) +
    geom_line(linewidth = 2.2, lineend = "round") + geom_point(size = 6.5) +
    geom_text(data = filter(d, x == 10), aes(label = paste0(s, "  ", pc(y))), hjust = 0, nudge_x = 0.5,
              colour = INK, size = TXT, family = FONT) +
    geom_text(data = filter(d, x == 1), aes(label = pc(y)), hjust = 1, nudge_x = -0.5, colour = INK2, size = TXT, family = FONT) +
    scale_colour_manual(values = cols, guide = "none") +
    scale_x_continuous(breaks = c(1, 5, 10), labels = c("1 year", "5 years", "10 years"), limits = c(-1.2, 20.5), expand = c(0, 0)) +
    scale_y_continuous(labels = pct_axis, limits = c(0.38, 0.74), breaks = seq(0.4, 0.7, 0.1)) +
    labs(x = NULL, y = NULL) + theme_poster("y")
}

# B. Focal sectors, same graduates, dot plot (ordinal ramp for 1 / 5 / 10 years)
chart_focal <- function() {
  rows <- c(unname(NAICS[FOCAL_SECTORS]), "All other sectors")
  lab <- c("Information" = "Information", "Finance & Insurance" = "Finance & Insurance",
           "Professional & Technical Services" = "Professional, Scientific\n& Technical", "Management of Companies" = "Management\nof Companies",
           "All other sectors" = "All other sectors")
  d <- t05 %>% filter(Sector %in% rows) %>%
    transmute(Sector, Y1 = `Same grads Y1 TSI`, Y5 = `Same grads Y5 TSI`, Y10 = `Same grads Y10 TSI`) %>%
    tidyr::pivot_longer(-Sector, names_to = "h", values_to = "v") %>%
    mutate(row = factor(lab[Sector], levels = rev(lab[rows])), h = factor(h, levels = c("Y1", "Y5", "Y10")))
  span <- d %>% group_by(row) %>% summarise(lo = min(v), hi = max(v))
  ggplot(d, aes(v, row)) +
    geom_segment(data = span, aes(x = lo, xend = hi, y = row, yend = row), colour = GRIDC, linewidth = 3.2) +
    geom_point(aes(fill = h), shape = 21, colour = CARD, size = 9, stroke = 1.6) +
    scale_y_discrete() +                                    # project rule: discrete y scale before geom_hline
    geom_hline(yintercept = 1.5, colour = CONTEXT, linewidth = 0.7) +
    geom_text(data = filter(d, h == "Y1"), aes(label = pc(v)), hjust = 0, nudge_x = 0.012, colour = INK2, size = TXT, family = FONT) +
    geom_text(data = filter(d, h == "Y10"), aes(label = pc(v)), hjust = 1, nudge_x = -0.012, colour = INK, size = TXT,
              family = FONT, fontface = "bold") +
    scale_fill_manual(values = c(Y1 = G_LIGHT, Y5 = G_MID, Y10 = G_DARK), labels = c("1 year", "5 years", "10 years")) +
    scale_x_continuous(labels = pct_axis, limits = c(0.33, 0.72), breaks = seq(0.35, 0.7, 0.05)) +
    labs(x = NULL, y = NULL) + theme_poster("x") +
    theme(axis.text.y = element_text(colour = INK, size = PT$chart, lineheight = 0.9), legend.position = "top",
          legend.justification = "left", legend.margin = margin(0, 0, 0, 0))
}

# C. Y1 TSI by graduation cohort: focal sectors vs all sectors
chart_cohorts <- function() {
  cohorts <- sort(unique(coh_all$Cohort))
  short <- substr(cohorts, 1, 4)
  d <- bind_rows(mutate(coh_all, s = "All sectors"), mutate(coh_foc, s = "Focal sectors")) %>%
    mutate(x = match(Cohort, cohorts), y = `Y1 TSI`)
  cols <- c("All sectors" = CONTEXT, "Focal sectors" = GARNET)
  ggplot(d, aes(x, y, colour = s)) +
    geom_line(linewidth = 2.2, lineend = "round") + geom_point(size = 6) +
    geom_text(data = filter(d, x == max(x)), aes(label = paste0(s, "  ", pc(y))), hjust = 0, nudge_x = 0.22,
              colour = INK, size = TXT, family = FONT) +
    geom_text(data = filter(d, x == 1), aes(label = pc(y)), hjust = 1, nudge_x = -0.22, colour = INK2, size = TXT, family = FONT) +
    scale_colour_manual(values = cols, guide = "none") +
    scale_x_continuous(breaks = seq_along(cohorts), labels = short, limits = c(-0.45, length(cohorts) + 4.0), expand = c(0, 0)) +
    scale_y_continuous(labels = pct_axis, limits = c(0.36, 0.72)) +
    labs(x = COHORT_AXIS, y = NULL) + theme_poster("y")
}

# D. Y1 TSI by school and cohort, USC Columbia highlighted
chart_usc <- function() {
  cohorts <- names(t03b)[grepl("^\\d{4}-\\d{4}$", names(t03b))]
  short <- substr(cohorts, 1, 4)
  d <- t03b %>% rename(inst = 1) %>% select(inst, all_of(cohorts)) %>%
    tidyr::pivot_longer(-inst, names_to = "cohort", values_to = "y") %>% mutate(x = match(cohort, cohorts)) %>% filter(!is.na(y))
  hi <- c("USC Columbia" = GARNET, "All public universities" = INK2)
  dh <- filter(d, inst %in% names(hi))
  lab <- c("USC Columbia" = "USC Columbia", "All public universities" = "All public")
  ggplot() +
    geom_line(data = filter(d, !inst %in% names(hi)), aes(x, y, group = inst), colour = CONTEXT, linewidth = 1) +
    geom_line(data = dh, aes(x, y, colour = inst), linewidth = 2.2, lineend = "round") +
    geom_point(data = dh, aes(x, y, colour = inst), size = 6) +
    geom_text(data = filter(dh, x == max(x)), aes(x, y, label = paste0(lab[inst], "  ", pc(y))), hjust = 0, nudge_x = 0.22,
              colour = INK, size = TXT, family = FONT) +
    geom_text(data = filter(dh, x == 1), aes(x, y, label = pc(y)), hjust = 1, nudge_x = -0.22, colour = INK2, size = TXT, family = FONT) +
    annotate("segment", x = 0.25, xend = 0.85, y = 0.92, yend = 0.92, colour = CONTEXT, linewidth = 1) +
    annotate("text", x = 1.0, y = 0.92, label = "Other public universities", hjust = 0, colour = INK2, size = TXT, family = FONT) +
    scale_colour_manual(values = hi, guide = "none") +
    scale_x_continuous(breaks = seq_along(cohorts), labels = short, limits = c(-0.45, length(cohorts) + 4.3), expand = c(0, 0)) +
    scale_y_continuous(labels = pct_axis, limits = c(0.38, 0.95), breaks = seq(0.4, 0.9, 0.1)) +
    labs(x = COHORT_AXIS, y = NULL) + theme_poster("y")
}

# E. USC Columbia actual vs holding its out-of-state share at the first cohort's level
chart_counterfactual <- function() {
  u <- usc_panel %>% mutate(k = seq_len(n()), x = `OOS share of entering freshmen`, y = `Y1 TSI`)
  x0 <- u$x[1]; b_lo <- cf_cal_lo$`Beta used`; b_hi <- cf_reg$`Beta used`
  u <- mutate(u, lo = y - b_lo * (x - x0), hi = y - b_hi * (x - x0))
  short <- substr(u$`PSEO cohort`, 1, 4)
  last <- nrow(u)
  ggplot(u, aes(k)) +
    geom_ribbon(aes(ymin = pmin(lo, hi), ymax = pmax(lo, hi)), fill = G_LIGHT, alpha = 0.45) +
    geom_line(aes(y = y), colour = GARNET, linewidth = 2.2, lineend = "round") +
    geom_point(aes(y = y), colour = GARNET, size = 6) +
    geom_text(data = u[last, ], aes(y = y, label = paste0("Actual  ", pc(y))), hjust = 0, nudge_x = 0.22, colour = INK, size = TXT, family = FONT) +
    geom_text(data = u[last, ], aes(y = (lo + hi) / 2,
              label = sprintf("Out-of-state share\nheld at %s:\n%s to %s", pc(x0), pc(min(lo, hi)), pc(max(lo, hi)))),
              hjust = 0, nudge_x = 0.22, colour = INK2, size = TXT, family = FONT, lineheight = 0.9) +
    geom_text(data = u[1, ], aes(y = y, label = pc(y)), hjust = 1, nudge_x = -0.22, colour = INK2, size = TXT, family = FONT) +
    scale_x_continuous(breaks = u$k, labels = short, limits = c(-0.45, last + 4.1), expand = c(0, 0)) +
    scale_y_continuous(labels = pct_axis, limits = c(0.4, 0.8)) +
    labs(x = COHORT_AXIS, y = NULL) + theme_poster("y")
}

# F. Each school's median pay 5 years out vs its 5-year TSI
chart_earnings <- function() {
  d <- e01 %>% filter(Group != "", Group != "Statewide", !is.na(Group)) %>%
    transmute(inst = Institution, x = `Y5 median earnings` / 1000, y = `Y5 TSI`, n = `Y5 grads with earnings`, usc = inst == "USC Columbia")
  off <- tibble::tribble(~inst, ~dx, ~dy, ~hj,
    "USC Columbia", 0.0, 0.042, 0.5, "Clemson", -0.4, -0.034, 0.5, "The Citadel", -0.4, 0.034, 0.5,
    "College of Charleston", 0.9, -0.014, 0, "Coastal Carolina", 0.0, -0.032, 0.5, "USC Upstate", 0.9, 0, 0,
    "Lander", 0.8, 0, 0, "Francis Marion", 0.8, -0.004, 0, "Winthrop", 0.25, -0.03, 1,
    "SC State", 0.0, 0.03, 0.5, "USC Aiken", 0.7, 0.01, 0, "USC Beaufort", 0.7, 0.006, 0)
  lab <- inner_join(d, off, by = "inst") %>% mutate(lx = x + dx, ly = y + dy)
  ggplot(d, aes(x, y)) +
    geom_point(aes(size = n, fill = usc), shape = 21, colour = CARD, stroke = 1.4) +
    geom_text(data = filter(lab, !usc), aes(lx, ly, label = inst, hjust = hj), colour = INK2, size = PT$chart_small / .pt, family = FONT) +
    geom_text(data = filter(lab, usc), aes(lx, ly, label = inst, hjust = hj), colour = INK, size = TXT, family = FONT, fontface = "bold") +
    scale_fill_manual(values = c(`FALSE` = CONTEXT, `TRUE` = GARNET), guide = "none") +
    scale_size(range = c(5, 22), guide = "none") +
    scale_x_continuous(labels = function(v) paste0("$", v, "K"), limits = c(44, 74), breaks = seq(45, 70, 5)) +
    scale_y_continuous(labels = pct_axis, limits = c(0.42, 0.81), breaks = seq(0.45, 0.8, 0.05)) +
    labs(x = "Median annual earnings 5 years out (2023 dollars)", y = NULL) + theme_poster("both")
}

# G. Focal-sector pipeline: graduates per year starting in SC vs elsewhere, vs DEW new jobs
chart_pipeline <- function() {
  sc_col <- grep("^Public grads employed in SC", names(t12), value = TRUE)
  any_col <- grep("^Public grads employed anywhere", names(t12), value = TRUE)
  rows <- unname(NAICS[FOCAL_SECTORS])
  lab <- c("Information" = "Information", "Finance & Insurance" = "Finance &\nInsurance",
           "Professional & Technical Services" = "Professional, Sci.\n& Technical", "Management of Companies" = "Management\nof Companies")
  base <- t12 %>% filter(`Focal sector` == "Yes") %>%
    transmute(Sector, stay = .data[[sc_col]], leave = .data[[any_col]] - .data[[sc_col]], jobs = `DEW projected net new jobs per year (2024-34)`) %>%
    mutate(row = factor(lab[Sector], levels = rev(lab[rows])))
  bars <- base %>% tidyr::pivot_longer(c(stay, leave), names_to = "part", values_to = "n") %>%
    mutate(part = factor(ifelse(part == "stay", "Start in SC", "Start elsewhere"), levels = c("Start in SC", "Start elsewhere")))
  ggplot() +
    geom_col(data = bars, aes(n, row, fill = part), position = position_stack(reverse = TRUE), width = 0.62, colour = CARD, linewidth = 1) +
    geom_point(data = base, aes(jobs, row, shape = "DEW new jobs per year"), fill = INK, colour = CARD, size = 9, stroke = 1.4) +
    geom_text(data = base, aes(stay / 2, row, label = ifelse(stay > 250, num(stay), "")), colour = "white", size = TXT, family = FONT, fontface = "bold") +
    geom_text(data = base, aes(stay + leave / 2, row, label = ifelse(leave > 250, num(leave), "")), colour = INK, size = TXT, family = FONT) +
    scale_fill_manual(values = c("Start in SC" = GARNET, "Start elsewhere" = G_LIGHT)) +
    scale_shape_manual(values = c("DEW new jobs per year" = 23)) +
    scale_x_continuous(labels = scales::comma, limits = c(0, max(base$stay + base$leave, base$jobs) * 1.05), expand = c(0, 0)) +
    labs(x = "People per year", y = NULL) + theme_poster("x") +
    theme(axis.text.y = element_text(colour = INK, size = PT$chart_small, lineheight = 0.88), legend.position = "none")
}

# =============================================================================
# 5. COPY (plain-English text; every number comes from section 2)
# =============================================================================
TITLE <- "How Sticky Is South Carolina's Talent?"
SUBTITLE <- sprintf("Where graduates of SC's %d public universities work 1, 5 and 10 years after graduation", n_public)
BYLINE <- "Stergos Trintis  |  USC Econ Scholars Program, Darla Moore School of Business"

WHY_TEXT <- paste0(
  "South Carolina invests heavily in its public universities. That investment builds the state's workforce ",
  "only if graduates go on to work here. The SC Department of Employment and Workforce (DEW) asked us to ",
  "measure how many do and where the state loses them.")
WHY_TEXT2 <- paste0(
  "We rebuilt the **Talent Stickiness Index (TSI)** that the Arizona PSEO Coalition and Arizona State ",
  "University created, so SC can benchmark itself against Arizona.")
QUESTIONS <- c(
  sprintf("How many graduates of SC's %d public universities work in SC 1, 5 and 10 years after graduating?", n_public),
  "Which sectors and schools lose the most graduates, and where do they go?",
  "**New since the Oct. 30 brown bag:** Do leavers come from higher-paying programs? Does out-of-state enrollment explain USC Columbia's decline?")

HOW_BULLETS <- c(
  "**Data:** U.S. Census Bureau Post-Secondary Employment Outcomes (PSEO), which links graduates to unemployment-insurance and federal job records.",
  sprintf("**Scope:** bachelor's graduates of SC's %d public universities, %s, in 3-year cohorts. These schools produce %s of employed SC bachelor's graduates.",
          n_public, y1_years, pc(public_share)),
  "**Focal sectors** (industry of the job): Information (NAICS 51), Finance & Insurance (52), Professional, Scientific & Technical Services (54) and Management of Companies (55).",
  sprintf("**Two views of cohorts:** the pooled view follows Arizona's method; the same-graduates view keeps only the %s cohorts seen at all three horizons, so changes reflect the same people.", same_years))
EXT_BULLETS <- c(
  sprintf("**Earnings:** PSEO median pay (%d dollars) by school and major. An earnings-weighted TSI weights each graduate by their program's median pay.", DOLLAR_YEAR),
  sprintf(paste0("**Out-of-state enrollment:** IPEDS residence of first-time freshmen, %d-%d, matched to the classes graduating %d years later. ",
                 "We regress TSI on that share across %d school-cohort cells, with school and cohort fixed effects and wild cluster bootstrap p-values."),
          ipeds_years[1], ipeds_years[2], OOS_BASE_LAG, n_cells))

KPIS <- list(
  list(big = paste0(pc(pooled$`Y1 TSI`), " \u2192 ", pc(pooled$`Y10 TSI`)),
       label = sprintf("of employed public graduates work in SC 1 and 10 years out (Arizona: %s \u2192 %s)", pc(ARIZONA_TSI[["y1"]]), pc(ARIZONA_TSI[["y10"]]))),
  list(big = pc(foc_same$`Same grads Y10 TSI`),
       label = sprintf("of focal-sector graduates still work in SC after 10 years, vs %s in all other sectors", pc(oth_same$`Same grads Y10 TSI`))),
  list(big = pc(usc_share_decline),
       label = sprintf("of the drop in 1-year TSI across cohorts traces to USC Columbia, which fell from %s to %s", pc(usc_cf[[2]]), pc(usc_cf[[3]]))),
  list(big = paste0(pc(usc_panel$`OOS share of entering freshmen`[1]), " \u2192 ", pc(tail(usc_panel$`OOS share of entering freshmen`, 1))),
       label = sprintf("out-of-state share of USC Columbia freshmen; it accounts for %s to %s of USC's drop",
                       pc(cf_cal_lo$`Share of USC's decline explained`), pc(cf_reg$`Share of USC's decline explained`))),
  list(big = sub("-", "\u2212", sprintf("%.1f pt", w10$`Weighted minus ordinary (pct pts)`), fixed = TRUE),
       label = "in the 10-year TSI when graduates are weighted by their program's pay. Losses are not concentrated in top-paying majors")
)

CHARTS <- list(
  list(head = "SC keeps fewer graduates than Arizona at every horizon",
       sub = "Share of employed graduates working in their home state, cohorts pooled (Arizona's method)", f = chart_headline, name = "A_sc_vs_arizona"),
  list(head = "The four knowledge sectors lose graduates fastest",
       sub = sprintf("Share working in SC, same graduates (%s cohorts)", same_years), f = chart_focal, name = "B_focal_sectors"),
  list(head = "Recent classes are far less likely to start their careers in SC",
       sub = "Share working in SC 1 year after graduation, by graduation cohort", f = chart_cohorts, name = "C_cohort_trend"),
  list(head = sprintf("USC Columbia accounts for %s of that drop", pc(usc_share_decline)),
       sub = sprintf("1-year TSI by school. Had USC kept its %s rate, the public rate would be %s, not %s",
                     names(usc_cf)[2] %>% sub("^Y1 TSI, (\\d{4}-\\d{4}) cohort$", "\\1", .), pc(public_cf), pc(filter(t03c, Institution == "All public universities")[[3]])),
       f = chart_usc, name = "D_usc_columbia"),
  list(head = "USC's shift to out-of-state students accounts for much of its decline",
       sub = sprintf("USC Columbia, 1-year TSI. Shaded: out-of-state share held at %s (range of estimates)", pc(usc_panel$`OOS share of entering freshmen`[1])),
       f = chart_counterfactual, name = "E_usc_out_of_state"),
  list(head = "Higher-paying schools keep fewer graduates",
       sub = sprintf("Each dot is a public university, 5 years out (employment-weighted r = %s). Dot size = graduates with earnings",
                     sub("-", "\u2212", sprintf("%.2f", r_school_y5), fixed = TRUE)),
       f = chart_earnings, name = "F_earnings_vs_tsi")
)

PIPE_TEXT <- sprintf(paste0(
  "On average, **%s** public graduates a year start careers in Professional, Scientific & Technical Services, ",
  "but only **%s** start in SC. DEW projects about **%s** new jobs a year there through 2034. Closing the %s-job ",
  "gap would mean keeping about %s of the **%s** who start elsewhere."),
  num(pst_any), num(pst_sc), num(pst_jobs), num(pst_jobs - pst_sc),
  pc((pst_jobs - pst_sc) / (pst_any - pst_sc)), num(pst_any - pst_sc))

POLICY <- c(
  sprintf(paste0("**Keep out-of-state graduates, not just in-state students.** About half of USC Columbia's recent freshmen came ",
                 "from other states, and they stay far less often than in-state students. Raising their 1-year stay rate by 10 points ",
                 "would lift USC's TSI by about %.0f points; internships, co-ops and early recruiting by SC employers are the most direct levers."),
          10 * tail(usc_panel$`OOS share of entering freshmen`, 1)),
  sprintf(paste0("**Compete regionally for knowledge-sector talent.** Of focal-sector graduates working outside SC 5 years out, ",
                 "%s work elsewhere in the South Atlantic (including Charlotte and Atlanta). In Management of Companies, ",
                 "more work there (%s) than in SC (%s)."),
          pc(leavers_sa), pc(mgmt_y5$`Rest of South Atlantic`), pc(mgmt_y5$`South Carolina`)),
  sprintf(paste0("**Retention efforts can be broad-based.** Leavers come from programs that pay only %s to %s more than ",
                 "stayers' programs, so the outflow is not concentrated in a few high-paying majors."), pc(pay_gap_lo), pc(pay_gap_hi)),
  "**Track TSI by school every year.** One campus drives most of the change, and PSEO makes annual, school-level monitoring inexpensive.")

CAVEATS <- c(
  sprintf("**Covered jobs only.** Self-employed, gig and military jobs are missed, and location is where the job is, not where the graduate lives. One year out, %s of graduates have a covered job.", pc(covered_y1)),
  "**Earnings are not split by job location.** The earnings-weighted TSI assumes stayers and leavers in a program earn the same, a simplifying assumption.",
  sprintf("**Out-of-state results are associations, not proof of cause.** The panel is small (%d school-cohort cells across %d schools), enrollment shifts may coincide with other changes, and freshmen are not graduates.", n_cells, n_public),
  sprintf("**DEW projections.** The +%s%% growth for Professional, Scientific & Technical Services matches the rate DEW lists for several other industries, suggesting a default. We are confirming it with DEW.",
          formatC(100 * dew_pst_growth, format = "f", digits = 2)))

SOURCES <- paste0(
  "**Sources:** U.S. Census Bureau, Post-Secondary Employment Outcomes (PSEO), SC flows and earnings files, release R2025Q4; ",
  "NCES IPEDS Fall Enrollment, residence of first-time freshmen; SC DEW, S.C. Industry Employment Projections 2024-2034; ",
  "Arizona PSEO Coalition / ASU Talent Stickiness report. Analysis in R; tables and code available on request.")

# =============================================================================
# 6. LAYOUT
# =============================================================================
draw_poster <- function() {
  grid.newpage()
  grid.rect(gp = gpar(fill = PAPER, col = NA))
  bottoms <- list()

  # ---- Banner: three tiles, one per panel, so nothing bridges a fold ------------
  for (p in names(PANEL)) rect_at(PANEL[[p]][1], BANNER_TOP, diff(PANEL[[p]]), BANNER_H, fill = GARNET, r = 0.25, what = paste("banner", p))
  L <- PANEL$left; C <- PANEL$center; R <- PANEL$right
  pad <- 0.5
  side_left <- function(y0) {
    yb <- put_text("USC ECON SCHOLARS", L[1] + pad, y0, diff(L) - 2 * pad, size = PT$banner_big, col = "white", face = "bold")
    put_text("Darla Moore School of Business<br>University of South Carolina<br>Fall 2026", L[1] + pad, yb + 0.2,
             diff(L) - 2 * pad, size = PT$banner, col = "#F3DADC", lh = 1.3)
  }
  side_right <- function(y0) {
    yr <- put_text("PREPARED FOR", R[1] + pad, y0, diff(R) - 2 * pad, size = PT$banner, col = "#F3DADC", face = "bold")
    yr <- put_text("SC Department of Employment and Workforce (DEW)", R[1] + pad, yr + 0.15, diff(R) - 2 * pad, size = 32, col = "white", face = "bold", lh = 1.15)
    put_text("Replicating Arizona's Talent Stickiness Index", R[1] + pad, yr + 0.25, diff(R) - 2 * pad, size = PT$banner, col = "#F3DADC")
  }
  centred <- function(f) { DRAW <<- FALSE; h <- f(0); DRAW <<- TRUE; f(BANNER_TOP + (BANNER_H - h) / 2) }
  centred(side_left); centred(side_right)
  # Title auto-fits the centre tile
  tw <- diff(C) - 2 * pad
  ts <- PT$title
  repeat { w <- convertWidth(grobWidth(textGrob(TITLE, gp = gpar(fontsize = ts, fontface = "bold", fontfamily = FONT))), "in", valueOnly = TRUE)
           if (w <= tw || ts <= 60) break; ts <- ts - 2 }
  side_centre <- function(y0) {
    yt <- put_text(TITLE, C[1] + pad, y0, tw, size = ts, col = "white", face = "bold", lh = 1.05, halign = 0.5)
    yt <- put_text(SUBTITLE, C[1] + pad, yt + 0.25, tw, size = PT$subtitle, col = "#F3DADC", halign = 0.5)
    put_text(BYLINE, C[1] + pad, yt + 0.3, tw, size = PT$byline, col = "white", face = "bold", halign = 0.5)
  }
  centred(side_centre)

  # ---- Left panel: 1 Why, 2 How -----------------------------------------------
  x <- L[1]; w <- diff(L); y <- BODY_TOP
  y <- section_header("1", "Why did we do this?", x, y, w)
  y <- put_text(WHY_TEXT, x, y, w) + 0.3
  y <- put_text(WHY_TEXT2, x, y, w) + 0.32
  y <- card("Questions we set out to answer", x, y, w, function(cx, cy, cw) put_bullets(QUESTIONS, cx, cy, cw, size = PT$body, gap = 0.16)) + 0.5
  y <- section_header("2", "How did we do this?", x, y, w)
  y <- card(NULL, x, y, w, fill = TINT, function(cx, cy, cw) {
    cy <- put_text("**TSI** = graduates working in SC \u00f7 graduates working anywhere in the U.S.", cx, cy, cw, size = 30, col = G_DARK, halign = 0.5)
    put_text("measured 1, 5 and 10 years after graduation", cx, cy + 0.12, cw, size = PT$small, col = INK2, halign = 0.5)
  }) + 0.4
  y <- put_bullets(HOW_BULLETS, x, y, w, size = PT$body, gap = 0.14) + 0.4
  y <- card("New analyses since the brown bag", x, y, w, function(cx, cy, cw) put_bullets(EXT_BULLETS, cx, cy, cw, size = PT$body - 1, gap = 0.2))
  # "At a glance" strip, bottom-aligned
  gg <- 0.25; gw <- (w - 2 * gg) / 3
  glance_h <- function() { DRAW <<- FALSE; on.exit(DRAW <<- TRUE)
    max(vapply(GLANCE, function(g) put_text(g[2], 0, put_text(g[1], 0, 0, gw - 0.4, size = 40, face = "bold", lh = 1) + 0.08,
                                               gw - 0.4, size = PT$small - 1, lh = 1.12), 1)) + 0.42 }
  gh <- glance_h(); SLACK$left <<- (BODY_BOTTOM - gh) - (y + 0.3); gy0 <- max(y + 0.3, BODY_BOTTOM - gh)
  for (i in seq_along(GLANCE)) {
    gx <- x + (i - 1) * (gw + gg)
    rect_at(gx, gy0, gw, gh, fill = TINT, what = paste("glance", i))
    yy <- put_text(GLANCE[[i]][1], gx + 0.2, gy0 + 0.21, gw - 0.4, size = 40, col = GARNET, face = "bold", halign = 0.5, lh = 1)
    put_text(GLANCE[[i]][2], gx + 0.2, yy + 0.08, gw - 0.4, size = PT$small - 1, col = INK2, halign = 0.5, lh = 1.12)
  }
  bottoms$left <- gy0 + gh

  # ---- Centre panel: 3 What did we find? ----------------------------------------
  x <- C[1]; w <- diff(C); y <- BODY_TOP
  y <- section_header("3", "What did we find?", x, y, w)
  n <- length(KPIS); gap <- 0.3; kw <- (w - (n - 1) * gap) / n; kp <- 0.25
  big_w <- function(s, size) convertWidth(grobWidth(textGrob(s, gp = gpar(fontsize = size, fontface = "bold", fontfamily = FONT))), "in", valueOnly = TRUE)
  ks <- PT$kpi
  while (ks > 40 && any(vapply(KPIS, function(k) big_w(k$big, ks), 1) > kw - 2 * kp)) ks <- ks - 2
  tile_h <- function(k) {
    DRAW <<- FALSE; on.exit(DRAW <<- TRUE)
    yy <- put_text(k$big, 0, 0, kw - 2 * kp, size = ks, face = "bold", lh = 1)
    put_text(k$label, 0, yy + 0.18, kw - 2 * kp, size = PT$kpi_label, lh = 1.2)
  }
  kh <- max(vapply(KPIS, tile_h, 1)) + 0.6
  for (i in seq_len(n)) {
    kx <- x + (i - 1) * (kw + gap)
    rect_at(kx, y, kw, kh, fill = GARNET, r = 0.2, what = paste("kpi", i))
    yy <- put_text(KPIS[[i]]$big, kx + kp, y + 0.3, kw - 2 * kp, size = ks, col = "white", face = "bold", halign = 0.5, lh = 1)
    put_text(KPIS[[i]]$label, kx + kp, yy + 0.18, kw - 2 * kp, size = PT$kpi_label, col = "#F3DADC", halign = 0.5, lh = 1.2)
  }
  y <- y + kh + 0.45
  cols <- 2; cgap <- 0.45; rgap <- 0.4; cw <- (w - cgap) / cols
  rows <- ceiling(length(CHARTS) / cols)
  ch <- (BODY_BOTTOM - y - (rows - 1) * rgap) / rows
  for (i in seq_along(CHARTS)) {
    cx <- x + ((i - 1) %% cols) * (cw + cgap); cy <- y + ((i - 1) %/% cols) * (ch + rgap)
    spec <- CHARTS[[i]]
    rect_at(cx, cy, cw, ch, fill = CARD, what = paste("chart card", i))
    p <- 0.32
    yy <- put_text(sprintf("<span style='color:%s'>%s</span>  %s", GARNET, LETTERS[i], spec$head), cx + p, cy + p, cw - 2 * p,
                   size = 31, face = "bold", lh = 1.12)
    yy <- put_text(spec$sub, cx + p, yy + 0.1, cw - 2 * p, size = PT$small, col = INK2, lh = 1.2)
    put_plot(spec$f(), cx + p * 0.6, yy + 0.15, cw - 1.2 * p, cy + ch - p * 0.6 - (yy + 0.15), spec$name)
  }
  bottoms$center <- y + rows * ch + (rows - 1) * rgap

  # ---- Right panel: 4 What does this mean? --------------------------------------
  x <- R[1]; w <- diff(R); y <- BODY_TOP
  y <- section_header("4", "What does this mean?", x, y, w)
  y <- card("Reality check: the talent pipeline vs DEW's projections", x, y, w, function(cx, cy, cw) {
    cy <- put_text(sprintf("Focal-sector graduates per year (%s classes, 1 year out) vs DEW projected net new SC jobs per year, 2024-2034",
                           pipeline_cohort), cx, cy, cw, size = PT$small, col = INK2, lh = 1.2)
    cy <- put_legend(list(list(label = "Start in SC", shape = "square", fill = GARNET),
                          list(label = "Start elsewhere", shape = "square", fill = G_LIGHT),
                          list(label = "DEW new jobs per year", shape = "diamond", fill = INK)), cx, cy + 0.15, cw)
    cy <- put_plot(chart_pipeline(), cx - 0.15, cy + 0.05, cw + 0.15, 4.25, "G_pipeline")
    put_text(PIPE_TEXT, cx, cy + 0.2, cw, size = PT$body - 3)
  }) + 0.3
  y <- card("Policy implications", x, y, w, function(cx, cy, cw) put_bullets(POLICY, cx, cy, cw, size = PT$body - 3, gap = 0.16)) + 0.3
  y <- card("Caveats", x, y, w, fill = "#FFFFFF", head_col = INK, border = GRIDC, function(cx, cy, cw) put_bullets(CAVEATS, cx, cy, cw, size = PT$small, gap = 0.14, bullet_col = MUTED))
  # Sources sit at the bottom of the panel
  src <- tb(SOURCES, x, 0, w, size = 18, col = MUTED, lh = 1.25); sh <- text_h(src)
  SLACK$right <<- (BODY_BOTTOM - sh) - (y + 0.3)
  ys <- max(y + 0.3, BODY_BOTTOM - sh)
  y <- put_text(SOURCES, x, ys, w, size = 18, col = MUTED, lh = 1.25, what = "sources")
  bottoms$right <- y
  bottoms
}

# Rules: nothing in a fold keep-out zone, nothing outside the margins, no panel overflow
check_layout <- function(bottoms, bleed = 0.03) {        # borders and anti-aliasing reach ~0.02 in past a box
  problems <- character(0)
  for (b0 in placed) {
    b <- b0; b$x0 <- b$x0 - bleed; b$x1 <- b$x1 + bleed; b$y0 <- b$y0 - bleed; b$y1 <- b$y1 + bleed
    for (f in FOLDS) if (b$x1 > f - 0.75 + 1e-6 && b$x0 < f + 0.75 - 1e-6)                # hard limit: 0.75 in of clear ink
      problems <- c(problems, sprintf("'%s' enters the fold zone at %g in (x %.2f to %.2f)", b$what, f, b$x0, b$x1))
    if (b$x0 < MARGIN - 0.05 - 1e-6 || b$x1 > W - MARGIN + 0.05 + 1e-6 || b$y0 < MARGIN - 0.05 - 1e-6 || b$y1 > H - MARGIN + 0.05 + 1e-6)
      problems <- c(problems, sprintf("'%s' is outside the %.2f in margin (x %.2f-%.2f, y %.2f-%.2f)", b$what, MARGIN, b$x0, b$x1, b$y0, b$y1))
  }
  for (p in names(bottoms)) if (bottoms[[p]] > BODY_BOTTOM + 1e-6)
    problems <- c(problems, sprintf("The %s panel runs %.2f in past the bottom margin", p, bottoms[[p]] - BODY_BOTTOM))
  unique(problems)
}

# =============================================================================
# 7. MAIN
# =============================================================================
CHART_OUT <- file.path(POSTER_DIR, "charts"); dir.create(CHART_OUT, showWarnings = FALSE)
PDF_FILE <- file.path(POSTER_DIR, "sc_talent_stickiness_poster.pdf")

message("Drawing the poster (", W, " x ", H, " in, font: ", FONT, ") ...")
cairo_pdf(PDF_FILE, width = W, height = H, family = FONT)
bottoms <- draw_poster()
invisible(dev.off())
problems <- check_layout(bottoms)
for (nm in names(CHART_QUEUE)) {                     # each chart alone, at its exact poster size
  q <- CHART_QUEUE[[nm]]
  ggsave(file.path(CHART_OUT, paste0(nm, ".pdf")), q$p, width = q$w, height = q$h, device = cairo_pdf, bg = CARD)
  ggsave(file.path(CHART_OUT, paste0(nm, ".png")), q$p, width = q$w, height = q$h, dpi = 300, bg = CARD)
}

# Previews are made by rasterising the PDF itself, so they show exactly what will print.
PREVIEW_DPI <- 60
bitmap <- pdftools::pdf_render_page(PDF_FILE, page = 1, dpi = PREVIEW_DPI, numeric = TRUE)[, , 1:3]   # rows = y, cols = x
png::writePNG(bitmap, file.path(POSTER_DIR, "poster_preview.png"))
shaded <- bitmap                                              # same image with the fold keep-out zones tinted blue
for (f in FOLDS) {
  xs <- seq(ceiling((f - FOLD_CLEAR) * PREVIEW_DPI) + 1, floor((f + FOLD_CLEAR) * PREVIEW_DPI))
  shaded[, xs, 1] <- shaded[, xs, 1] * 0.82; shaded[, xs, 2] <- shaded[, xs, 2] * 0.88
  shaded[, round(f * PREVIEW_DPI), ] <- rep(c(0.12, 0.47, 0.71), each = dim(shaded)[1])
}
png::writePNG(shaded, file.path(POSTER_DIR, "poster_fold_check.png"))

# Pixel check on the rasterised PDF: confirm no ink in the fold zones or the edge margin.
# This catches anything drawn outside its box (e.g. a chart legend), which the box checks cannot see.
ink_check <- function(img, dpi = PREVIEW_DPI, fold_zone = 0.75, edge = 0.6) {
  ink <- apply(img < 0.97, c(1, 2), any)                     # rows = y, cols = x
  cols <- function(a, b) seq(ceiling(a * dpi) + 1, floor(b * dpi))
  out <- character(0)
  for (f in FOLDS) { n <- sum(ink[, cols(f - fold_zone, f + fold_zone)])
    if (n > 0) out <- c(out, sprintf("Pixel check: %d ink pixels within %.2f in of the fold at %g in", n, fold_zone, f)) }
  e <- ceiling(edge * dpi)
  n_edge <- sum(ink[seq_len(e), ]) + sum(ink[nrow(ink) - seq_len(e) + 1, ]) + sum(ink[, seq_len(e)]) + sum(ink[, ncol(ink) - seq_len(e) + 1])
  if (n_edge > 0) out <- c(out, sprintf("Pixel check: %d ink pixels inside the %.1f in edge margin", n_edge, edge))
  out
}
problems <- c(problems, ink_check(bitmap))

cat(sprintf("Panel bottoms (limit %.2f in): left %.2f, centre %.2f, right %.2f | spare space: left %.2f in, right %.2f in\n",
            BODY_BOTTOM, bottoms$left, bottoms$center, bottoms$right, SLACK$left, SLACK$right))
if (length(problems)) {
  cat("LAYOUT PROBLEMS:\n", paste0("  - ", problems, collapse = "\n"), "\n")
  stop("Fix the layout problems above before printing.")
}
cat("Layout checks passed (boxes and pixels): no ink within 0.75 in of a fold or 0.6 in of the edge.\n")
cat("Saved", PDF_FILE, "\n")
