# =============================================================================
# 05_out_of_state.R -- does out-of-state enrollment explain falling stickiness,
# and in particular USC Columbia's decline?
#
# Input : data/raw_data/ipeds/ef*c*.csv                        IPEDS residence of first-time students
#         data/saved_data/pseof_sc_bachelors_prepared.csv      made by 01 (TSI counts by school x cohort)
#         data/saved_data/sc_tsi_tables.xlsx                   made by 02 (O sheets are ADDED)
# Output: data/saved_data/05_out_of_state_checks.txt
#         new "O" sheets in sc_tsi_tables.xlsx; charts 11 and 12
#
# DESIGN
#   Treatment: out-of-state share of first-time, degree-seeking freshmen
#       OOS = (all - South Carolina - residence unknown) / (all - residence unknown)
#   IPEDS collects residence only in even years; odd years are filled by straight-line
#   interpolation of the COUNTS (not the shares), school by school.
#   Each PSEO cohort spans three graduation years (e.g. 2001-2003). With lag L, its
#   entering classes are those three years minus L (L = 4: 1997-1999). The cohort's OOS
#   share is the enrollment-weighted share over those three entering classes.
#
#   Model (one row per school x cohort, weighted by employed graduates):
#       TSI_it = beta * OOS_it + school_i + cohort_t + error
#   School effects absorb anything fixed about a school (location, mission, programs).
#   Cohort effects absorb anything common to all schools in a cohort (recessions, the SC
#   job market). beta is identified only from schools whose OOS share moved relative to
#   the others.
#
#   Reading beta: if in-state entrants later work in SC at rate s_in and out-of-state
#   entrants at rate s_out, then TSI = s_in - (s_in - s_out) * OOS, so -beta estimates
#   the gap s_in - s_out. A 10-point rise in OOS share moves TSI by 10 x beta points.
#
#   Inference: only 12 schools (clusters). Conventional clustered standard errors
#   over-reject with so few clusters, so we report CR1 errors with t(11) critical values
#   AND a wild cluster restricted bootstrap (Webb six-point weights), the standard
#   small-cluster fix (Cameron, Gelbach and Miller 2008; Webb 2023).
#
#   This is descriptive, not causal: a school that recruits more out-of-state students
#   may change in other ways at the same time (programs, selectivity, honors college).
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

`%p%` <- function(a, b) paste0(a, b)
ARROW <- "\u2192"
LINE_SC <- 45; LINE_UNKNOWN <- c(57, 98); LINE_FOREIGN <- 90; LINE_TOTAL <- 99
LINE_SUBTOTALS <- c(58, 999)     # "United States total" rows, which would double count
# External benchmarks: in-state minus out-of-state stay rates for bachelor's graduates, one
# year out, from states that track residency at enrollment (see the O00 notes sheet):
# Oklahoma 89% vs 48% (41 pts), Idaho ~75% vs ~33% (~42 pts), Maryland 85% vs 31% (54 pts).
CALIBRATED_GAPS <- c(low = 0.40, high = 0.55)
inst_names <- setNames(PUBLIC_INSTITUTIONS$inst_name, PUBLIC_INSTITUTIONS$institution)

# =============================================================================
# 1. IPEDS: READ, CHECK, INTERPOLATE
# =============================================================================
read_ipeds <- function() {
  files <- list.files(IPEDS_DIR, pattern = "^ef.*c.*\\.csv$", ignore.case = TRUE, full.names = TRUE)
  if (!length(files)) stop("No IPEDS EF..C files found in ", IPEDS_DIR)
  bind_rows(lapply(files, function(f) {
    d <- read_csv(f, col_types = cols(.default = col_character()))
    names(d) <- tolower(trimws(names(d)))
    d <- mutate(d, across(everything(), ~ trimws(gsub('"', "", .x, fixed = TRUE))))
    yr <- as.integer(sub("^ef(\\d+).*$", "\\1", tolower(basename(f))))
    yr <- ifelse(yr < 100, 1900 + yr, yr)
    if ("part" %in% names(d)) d <- filter(d, part == "C")     # 1996 file stacks several parts
    d %>% filter(unitid %in% IPEDS_UNITID) %>%
      transmute(unitid, year = yr, file = basename(f), line = as.integer(line),
                all = as.numeric(efres01),          # all first-time degree-seeking freshmen
                hs  = as.numeric(efres02))          # of whom graduated high school in past 12 months
  }))
}

# One row per school x year with the counts we need, for both freshman definitions
summarise_ipeds <- function(raw) {
  raw %>% filter(!line %in% LINE_SUBTOTALS) %>% group_by(unitid, year, file) %>%
    summarise(
      total = sum(all[line == LINE_TOTAL]),  sc = sum(all[line == LINE_SC]),
      unknown = sum(all[line %in% LINE_UNKNOWN]), foreign = sum(all[line == LINE_FOREIGN]),
      parts = sum(all[line != LINE_TOTAL]),
      total_hs = sum(hs[line == LINE_TOTAL], na.rm = TRUE), sc_hs = sum(hs[line == LINE_SC], na.rm = TRUE),
      unknown_hs = sum(hs[line %in% LINE_UNKNOWN], na.rm = TRUE),
      .groups = "drop") %>%
    mutate(institution = names(IPEDS_UNITID)[match(unitid, IPEDS_UNITID)],
           inst_name = unname(inst_names[institution]),
           oos_share = (total - sc - unknown) / (total - unknown))
}

# Fill odd years by interpolating counts within each school
interpolate_counts <- function(s) {
  years <- seq(min(s$year), max(s$year))
  cols <- c("total", "sc", "unknown", "foreign", "total_hs", "sc_hs", "unknown_hs")
  bind_rows(lapply(split(s, s$institution), function(d) {
    out <- tibble::tibble(institution = d$institution[1], inst_name = d$inst_name[1], year = years,
                          reported = years %in% d$year)
    for (col in cols) out[[col]] <- approx(d$year, d[[col]], xout = years)$y
    out
  }))
}

# Out-of-state numerator and known-residence denominator under each definition
oos_parts <- function(y, def) {
  switch(def,
    all      = list(num = y$total - y$sc - y$unknown,                 den = y$total - y$unknown),
    hs       = list(num = y$total_hs - y$sc_hs - y$unknown_hs,        den = y$total_hs - y$unknown_hs),
    domestic = list(num = y$total - y$sc - y$unknown - y$foreign,     den = y$total - y$unknown - y$foreign))
}

# OOS share for every school x PSEO cohort, given a lag (or several lags pooled)
cohort_oos <- function(yearly, cohorts, lags, def = "all") {
  bind_rows(lapply(cohorts, function(g) {
    entry <- unlist(lapply(lags, function(L) (g:(g + 2)) - L))
    y <- filter(yearly, year %in% entry)
    p <- oos_parts(y, def)
    tibble::tibble(institution = y$institution, num = p$num, den = p$den, year = y$year) %>%
      group_by(institution) %>%
      summarise(oos = sum(num) / sum(den), entry_years = sprintf("%d-%d", min(year), max(year)),
                n_entry_years = n_distinct(year), .groups = "drop") %>%
      mutate(grad_cohort = as.character(g))
  }))
}

# =============================================================================
# 2. PSEO PANEL (school x cohort TSI from 01)
# =============================================================================
load_panel <- function() {
  f <- read_csv(PREPARED_FILE, col_types = cols(.default = col_character())) %>%
    mutate(agg_level_pseo = as.integer(agg_level_pseo),
           across(c(y1_grads_emp, y1_grads_emp_instate, y5_grads_emp, y5_grads_emp_instate), as.numeric))
  inst  <- filter(f, agg_level_pseo == AGG[["inst"]], inst_level == "I")
  valid <- inst$institution[!is.na(inst$y1_grads_emp)]
  f %>% filter(agg_level_pseo == AGG[["inst_cohort"]], inst_level == "I", institution %in% valid,
               grad_cohort != "0000", !is.na(y1_grads_emp)) %>%
    transmute(institution, inst_name = unname(inst_names[institution]), grad_cohort, cohort,
              y1_emp = y1_grads_emp, y1_tsi = y1_grads_emp_instate / y1_grads_emp,
              y5_emp = y5_grads_emp, y5_tsi = y5_grads_emp_instate / y5_grads_emp)
}

# =============================================================================
# 3. ESTIMATION: two-way fixed effects, CR1 errors, wild cluster bootstrap
# =============================================================================
fe_design <- function(d) {
  D <- model.matrix(~ factor(institution) + factor(grad_cohort), data = d)   # intercept + FE
  list(D = D, X = cbind(oos = d$x, D))
}

# Coefficient on the first column of X, with CR1 cluster-robust t statistic
fit_t <- function(X, y, w, cl) {
  fit <- lm.wfit(X, y, w)
  b <- fit$coefficients[1]; e <- fit$residuals
  bread <- solve(crossprod(X * sqrt(w)))
  scores <- rowsum(X * (w * e), cl)                 # one row per cluster: sum of x_i w_i e_i
  G <- nrow(scores); N <- nrow(X); K <- ncol(X)
  V <- (G / (G - 1)) * ((N - 1) / (N - K)) * bread %*% crossprod(scores) %*% bread
  se <- sqrt(V[1, 1])
  list(b = unname(b), se = se, t = unname(b / se), G = G, N = N, ssr = sum(w * e^2))
}

# Wild cluster restricted bootstrap p-value for H0: beta = 0 (Webb six-point weights)
wild_p <- function(X, D, y, w, cl, B = N_BOOT, seed = 20261123) {
  t0 <- fit_t(X, y, w, cl)$t
  r  <- lm.wfit(D, y, w)                            # model with beta = 0 imposed
  ids <- as.integer(factor(cl)); G <- max(ids)
  webb <- c(-sqrt(3 / 2), -1, -sqrt(1 / 2), sqrt(1 / 2), 1, sqrt(3 / 2))
  set.seed(seed)
  tb <- vapply(seq_len(B), function(i) {
    v <- sample(webb, G, replace = TRUE)[ids]
    fit_t(X, r$fitted.values + v * r$residuals, w, cl)$t
  }, numeric(1))
  mean(abs(tb) >= abs(t0))
}

estimate <- function(d, outcome = "y1_tsi", weight = "y1_emp", boot = TRUE) {
  d <- d[!is.na(d[[outcome]]) & !is.na(d$x), ]
  d <- d %>% group_by(grad_cohort) %>% filter(n() >= 2) %>% ungroup()   # a cohort needs 2+ schools
  des <- fe_design(d)
  w <- if (is.null(weight)) rep(1, nrow(d)) else d[[weight]] / mean(d[[weight]])
  y <- d[[outcome]]
  f <- fit_t(des$X, y, w, d$institution)
  r <- lm.wfit(des$D, y, w)
  crit <- qt(0.975, f$G - 1)
  list(b = f$b, se = f$se, t = f$t, p_t = 2 * pt(-abs(f$t), f$G - 1),
       p_boot = if (boot) wild_p(des$X, des$D, y, w, d$institution) else NA_real_,
       lo = f$b - crit * f$se, hi = f$b + crit * f$se,
       within_r2 = 1 - f$ssr / sum(w * r$residuals^2), N = f$N, G = f$G,
       fit = lm.wfit(des$X, y, w), design = des, data = d, w = w)
}

# =============================================================================
# 4. TABLES
# =============================================================================
spec_row <- function(label, est, lag_label, outcome_label, def_label, weight_label) {
  tibble::tibble(Specification = label, `Lag (grad year - entry year)` = lag_label, Outcome = outcome_label,
                 `Out-of-state definition` = def_label, Weights = weight_label,
                 `Beta (TSI per unit OOS share)` = est$b,
                 `Effect of +10 pts OOS share (pct pts of TSI)` = 10 * est$b,
                 `CR1 std. error` = est$se, `p-value, t(G-1)` = est$p_t,
                 `p-value, wild cluster bootstrap` = est$p_boot,
                 `95% CI low` = est$lo, `95% CI high` = est$hi,
                 `Implied stay-rate gap, in-state minus out-of-state (pct pts)` = -100 * est$b,
                 `Within R-squared` = est$within_r2, `School x cohort cells` = est$N, Schools = est$G)
}

NOTES <- tibble::tribble(
  ~`Sheet / term`, ~`What it shows`,
  "O01 OOS share by entry year", "Out-of-state share of first-time freshmen at each public university, every reported (even) IPEDS year 1996-2018.",
  "O02 Panel", "The regression panel: one row per school x PSEO cohort, with its matched entering classes (main lag), out-of-state share, Y1 and Y5 TSI.",
  "O03 Regressions", "Two-way fixed-effects estimates of TSI on out-of-state share: main specification, other lags, other definitions, Y5 outcome, unweighted.",
  "O04 Leave one school out", "The main specification re-estimated 12 times, dropping one school each time. Shows whether one school drives the result.",
  "O05 USC counterfactual", "How much of USC Columbia's Y1 TSI decline, and of the public decline, the rise in USC's out-of-state share accounts for, under the regression and under externally calibrated stay-rate gaps.",
  "O06 Long differences", "Each school's change in out-of-state share and in Y1 TSI from its first to its latest PSEO cohort (the variation behind chart 12).",
  "", "",
  "DEFINITIONS", "",
  "Out-of-state share (OOS)", "(First-time degree-seeking freshmen - SC residents - residence unknown) / (all - residence unknown). IPEDS EFRES01. Foreign students count as out-of-state.",
  "Recent high-school graduates", "Same share using only freshmen who finished high school in the prior 12 months (IPEDS EFRES02); their reported residence is closest to their home state.",
  "Domestic only", "Out-of-state share excluding foreign students from both numerator and denominator.",
  "Odd years", "IPEDS collects residence only in even years. Odd-year COUNTS are interpolated in a straight line between neighbors; shares are then recomputed.",
  "Lag", "Graduation year minus entering year. A PSEO cohort graduating 2001-2003 is matched to entering classes 1997-1999 at lag 4. 'Lags 4-6 pooled' averages over entering years 1995-1999 for that cohort, mimicking spread-out time to degree.",
  "Model", "TSI = beta x OOS share + school effect + cohort effect. Weighted by employed graduates (so the estimate describes the average graduate) unless marked unweighted.",
  "Beta", "Change in TSI (as a share) per one-unit change in OOS share. -beta estimates how much less likely an out-of-state entrant is to work in SC than an in-state entrant, if those stay rates are stable.",
  "CR1 std. error", "Cluster-robust by school, with small-sample correction; p-values and confidence intervals use t with 11 degrees of freedom.",
  "Wild cluster bootstrap", "Restricted wild bootstrap with Webb six-point weights, " %p% format(N_BOOT, big.mark = ",") %p% " draws, clustered by school. Reliable with few clusters.",
  "Within R-squared", "Share of the variation left after school and cohort effects that the OOS share explains.",
  "Why calibrate", "If out-of-state share also proxies other changes at a school (selectivity, honors college, a more national job market for ALL its graduates), the regression overstates the pure composition effect. States that track residency report in-state vs out-of-state stay gaps of roughly 40-55 pts one year out (Oklahoma State Regents: 89% vs 48%; Idaho State Board: about 75% vs about 33%; Maryland Higher Education Commission: at least 85% vs at least 31%). Those reports divide by all graduates rather than employed graduates, so on PSEO's basis the gap would be somewhat larger; the calibrated rows are therefore conservative.",
  "Not causal", "Schools that recruit more out-of-state students may change in other ways at the same time (programs, selectivity, honors college, rankings). Entering freshmen are not graduates: transfers and non-completers differ between groups, which tends to weaken (attenuate) the estimate.",
  "Sources", "IPEDS Fall Enrollment, Residence and Migration of First-Time Freshmen (EF C files), NCES. UNITID-to-OPE ID crosswalk from the College Scorecard. TSI from Census PSEO, release R2025Q4."
)

# =============================================================================
# 5. EXCEL OUTPUT (adds sheets; never edits the T or E sheets)
# =============================================================================
oos_format <- function(head) {
  if (grepl("pct pts", head, fixed = TRUE)) return("0.0")
  if (grepl("p-value", head, fixed = TRUE)) return("0.000")
  if (grepl("^Beta|std. error|CI low|CI high|R-squared", head)) return("0.000")
  if (grepl("^\\d{4}$", head)) return("0.0%")
  if (any(vapply(c("share", "Share", "TSI", "explained"), grepl, logical(1), x = head, fixed = TRUE))) return("0.0%")
  if (any(vapply(c("employed", "freshmen", "cells", "Schools"), grepl, logical(1), x = head, fixed = TRUE))) return("#,##0")
  NULL
}

add_sheets <- function(sheets, path) {
  wb <- loadWorkbook(path)
  header <- createStyle(textDecoration = "bold", wrapText = TRUE, valign = "top")
  for (name in names(sheets)) {
    if (name %in% names(wb)) removeWorksheet(wb, name)
    data <- sheets[[name]]; notes <- grepl("notes", name)
    addWorksheet(wb, name)
    writeData(wb, name, data, headerStyle = header)
    if (!notes) freezePane(wb, name, firstRow = TRUE)
    widths <- numeric(ncol(data))
    for (j in seq_along(data)) {
      head <- names(data)[j]; x <- data[[j]]
      fmt <- if (notes) NULL else oos_format(head)
      if (!is.null(fmt) && is.numeric(x) && nrow(data) > 0)
        addStyle(wb, name, createStyle(numFmt = fmt), rows = 2:(nrow(data) + 1), cols = j, gridExpand = TRUE)
      shown <- if (is.numeric(x)) format(round(x[seq_len(min(29, length(x)))], 3)) else as.character(x)
      widths[j] <- min(max(nchar(head) * 0.9, nchar(shown), 8, na.rm = TRUE) + 2, if (notes) 60 else 34)
    }
    if (notes) {
      widths[2] <- 120
      addStyle(wb, name, createStyle(textDecoration = "bold"), rows = which(data[[1]] == "DEFINITIONS") + 1, cols = 1)
    }
    setColWidths(wb, name, cols = seq_along(data), widths = widths)
  }
  saveWorkbook(wb, path, overwrite = TRUE)
}

# =============================================================================
# 6. CHARTS (same style tokens as 03_make_charts.R)
# =============================================================================
SURFACE <- "#ffffff"
INK <- "#0b0b0b"; INK2 <- "#52514e"; MUTED <- "#898781"
GRID <- "#e1e0d9"; AXIS <- "#c3c2b7"
BLUE <- "#2a78d6"; CONTEXT <- "#c3c2b7"
TXT <- 10.5 / .pt
pct <- function(v, digits = 0) sprintf(paste0("%.", digits, "f%%"), 100 * v)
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
  if (grid == "y") t <- t + theme(panel.grid.major.x = element_blank())
  if (grid == "x") t <- t + theme(panel.grid.major.y = element_blank())
  t
}
save_chart <- function(p, name) {
  dir.create(CHART_DIR, showWarnings = FALSE, recursive = TRUE)
  ggsave(file.path(CHART_DIR, name), p, width = 11, height = 6.19, dpi = 200, bg = SURFACE)
  message("  ", name)
}
SOURCE_OOS <- paste("Source: NCES IPEDS Fall Enrollment, residence of first-time degree-seeking freshmen",
                    "(reported in even years); SC public universities.")

# 11. Out-of-state share of entering freshmen, USC Columbia highlighted
c11_oos_trend <- function(yearly) {
  d <- yearly %>% filter(reported) %>% mutate(oos = (total - sc - unknown) / (total - unknown))
  pub <- d %>% group_by(year) %>%
    summarise(oos = sum(total - sc - unknown) / sum(total - unknown)) %>% mutate(inst_name = "All public universities")
  hi <- bind_rows(filter(d, inst_name == "USC Columbia") %>% select(year, oos, inst_name), pub)
  cols <- c("USC Columbia" = BLUE, "All public universities" = INK2)
  last <- max(d$year); first <- min(d$year)
  p <- ggplot() +
    geom_line(data = filter(d, inst_name != "USC Columbia"), aes(year, oos, group = inst_name),
              colour = CONTEXT, linewidth = 0.55) +
    geom_line(data = hi, aes(year, oos, colour = inst_name), linewidth = 1.2, lineend = "round") +
    geom_point(data = hi, aes(year, oos, fill = inst_name), shape = 21, colour = SURFACE, size = 3.2, stroke = 1.1) +
    geom_text(data = filter(hi, year == last), aes(year, oos, label = paste0(inst_name, "  ", pct(oos))),
              hjust = 0, nudge_x = 0.35, colour = INK, size = TXT) +
    geom_text(data = filter(hi, year == first), aes(year, oos, label = pct(oos)), hjust = 1, nudge_x = -0.35,
              colour = INK2, size = TXT) +
    annotate("segment", x = first - 0.6, xend = first + 0.4, y = 0.68, yend = 0.68, colour = CONTEXT, linewidth = 0.55) +
    annotate("text", x = first + 0.7, y = 0.68, label = "Other public universities", hjust = 0, colour = INK, size = TXT) +
    scale_colour_manual(values = cols, guide = "none") + scale_fill_manual(values = cols, guide = "none") +
    scale_x_continuous(breaks = seq(first, last, 2), limits = c(first - 1.4, last + 6.5), expand = c(0, 0)) +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 0.7)) +
    labs(title = sprintf("USC Columbia's out-of-state share of freshmen doubled, from %s to a peak of %s",
                         pct(hi$oos[hi$inst_name == "USC Columbia" & hi$year == first]),
                         pct(max(hi$oos[hi$inst_name == "USC Columbia"]))),
         subtitle = "Out-of-state share of first-time degree-seeking freshmen, by year they entered",
         x = "Fall of entering year", y = NULL, caption = SOURCE_OOS) +
    theme_tsi("y")
  save_chart(p, "11_out_of_state_share_by_school.png")
}

# 12. Long differences: change in OOS share vs change in Y1 TSI, first to latest cohort
c12_long_difference <- function(ld, beta) {
  d <- ld %>% mutate(usc = Institution == "USC Columbia",
                     x = `Change in OOS share (pct pts)`, y = `Change in Y1 TSI (pct pts)`)
  xm <- weighted.mean(d$x, d$`Y1 employed, latest`); ym <- weighted.mean(d$y, d$`Y1 employed, latest`)
  line <- tibble::tibble(x = c(min(d$x) - 2, max(d$x) + 2)) %>% mutate(y = ym + beta * (x - xm))
  off <- tibble::tribble(~Institution, ~dx, ~dy, ~hj,
    "USC Columbia", -1.4, 0, 1, "Clemson", 1.6, 0.7, 0, "College of Charleston", -1.3, -0.5, 1,
    "Coastal Carolina", 1.2, -1.0, 0, "USC Upstate", 1.0, 0.5, 0, "Winthrop", -1.0, 0.7, 1,
    "Francis Marion", -1.0, -0.7, 1, "USC Aiken", -1.0, -0.9, 1, "Lander", 1.0, 0.3, 0,
    "SC State", 1.0, 0.0, 0, "The Citadel", 1.0, 0.0, 0, "USC Beaufort", 1.0, 0.6, 0)
  lab <- inner_join(d, off, by = "Institution") %>% mutate(lx = x + dx, ly = y + dy)
  p <- ggplot(d, aes(x, y)) +
    geom_hline(yintercept = 0, colour = AXIS, linewidth = 0.4) +
    geom_vline(xintercept = 0, colour = AXIS, linewidth = 0.4) +
    geom_line(data = line, aes(x, y), colour = MUTED, linewidth = 0.7, linetype = "22") +
    geom_point(aes(size = `Y1 employed, latest`, fill = usc), shape = 21, colour = SURFACE, stroke = 1) +
    geom_text(data = filter(lab, !usc), aes(lx, ly, label = Institution, hjust = hj), colour = INK2, size = TXT) +
    geom_text(data = filter(lab, usc), aes(lx, ly, label = Institution, hjust = hj), colour = INK, fontface = "bold", size = TXT) +
    annotate("text", x = 24, y = ym + beta * (24 - xm) + 7.5,
             label = sprintf("Slope from the fixed-effects model: %.2f", beta), hjust = 0.5, colour = MUTED, size = 9.5 / .pt) +
    scale_fill_manual(values = c(`FALSE` = CONTEXT, `TRUE` = BLUE), guide = "none") +
    scale_size(range = c(3, 14), guide = "none") +
    scale_x_continuous(labels = function(v) paste0(ifelse(v > 0, "+", ""), v), expand = expansion(mult = 0.1)) +
    scale_y_continuous(labels = function(v) paste0(ifelse(v > 0, "+", ""), v), expand = expansion(mult = 0.1)) +
    labs(title = "Schools that added out-of-state students lost stickiness",
         subtitle = "Change from each school's first to its latest PSEO cohort, percentage points. Dot size = employed graduates.",
         x = sprintf("Change in out-of-state share of matched entering freshmen (lag %d)", OOS_BASE_LAG),
         y = "Change in share working in SC, 1 year out",
         caption = paste0(SOURCE_OOS, "\nTSI: U.S. Census Bureau PSEO. Association, not proof of cause.")) +
    theme_tsi("both")
  save_chart(p, "12_oos_change_vs_tsi_change.png")
}


# 13. USC Columbia: actual Y1 TSI vs a path holding its out-of-state share at the first cohort's level
c13_usc_counterfactual <- function(base_d, b_lo, b_hi) {
  u <- filter(base_d, inst_name == "USC Columbia") %>% arrange(grad_cohort)
  x0 <- u$x[1]
  d <- u %>% transmute(cohort, k = seq_along(cohort), actual = y1_tsi,
                       cf_lo = y1_tsi - b_lo * (x - x0), cf_hi = y1_tsi - b_hi * (x - x0))
  last <- nrow(d)
  p <- ggplot(d, aes(k)) +
    geom_ribbon(aes(ymin = pmin(cf_lo, cf_hi), ymax = pmax(cf_lo, cf_hi)), fill = "#cde2fb") +
    geom_line(aes(y = actual), colour = BLUE, linewidth = 1.2, lineend = "round") +
    geom_point(aes(y = actual), shape = 21, fill = BLUE, colour = SURFACE, size = 3.3, stroke = 1.1) +
    geom_text(data = d[last, ], aes(y = actual, label = paste0("Actual  ", pct(actual))), hjust = 0, nudge_x = 0.15,
              colour = INK, size = TXT) +
    geom_text(data = d[last, ], aes(y = (cf_lo + cf_hi) / 2,
              label = sprintf("If out-of-state share had stayed at %s:\n%s to %s", pct(x0), pct(min(cf_lo, cf_hi)), pct(max(cf_lo, cf_hi)))),
              hjust = 0, nudge_x = 0.15, colour = INK2, size = TXT, lineheight = 0.95) +
    geom_text(data = d[1, ], aes(y = actual, label = pct(actual)), hjust = 1, nudge_x = -0.15, colour = INK2, size = TXT) +
    scale_x_continuous(breaks = d$k, labels = d$cohort, limits = c(0.5, last + 3.1), expand = c(0, 0)) +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0.4, 0.8)) +
    labs(title = "Most of USC Columbia's decline tracks its shift toward out-of-state students",
         subtitle = "USC Columbia, share of employed graduates working in SC one year out, by graduation cohort",
         x = "Graduation cohort", y = NULL,
         caption = paste0("Shaded range: holding USC's out-of-state share at its first-cohort level, using a stay-rate gap from ",
                          round(-100 * b_lo), " pts (other states' reports)\nto ", round(-100 * b_hi),
                          " pts (regression estimated without USC). Sources: Census PSEO; NCES IPEDS. Association, not proof of cause.")) +
    theme_tsi("y")
  save_chart(p, "13_usc_counterfactual.png")
}

# =============================================================================
# 7. MAIN
# =============================================================================
if (!file.exists(TABLES_FILE)) stop("Run 02_build_tables.R first (", basename(TABLES_FILE), " not found).")
message("Reading IPEDS files from ", IPEDS_DIR, " ...")
raw    <- read_ipeds()
yearly <- summarise_ipeds(raw)
filled <- interpolate_counts(yearly)
panel  <- load_panel()
cohorts <- sort(as.integer(unique(panel$grad_cohort)))

# ---- Checks -------------------------------------------------------------------
out <- character(0); fails <- 0
say <- function(...) out <<- c(out, paste0(...))
check <- function(ok, text) { if (!isTRUE(ok)) fails <<- fails + 1
  say("  [", if (isTRUE(ok)) "OK" else "CHECK FAILED", "] ", text) }
say("SC TALENT STICKINESS -- OUT-OF-STATE ENROLLMENT DATA CHECKS"); say(strrep("=", 70))
say("IPEDS files: ", paste(sort(unique(yearly$file)), collapse = ", "))
say("Years: ", paste(sort(unique(yearly$year)), collapse = ", "))
say(""); say("1. COVERAGE")
check(all(table(yearly$year) == length(IPEDS_UNITID)), sprintf("All %d public universities appear in every IPEDS year", length(IPEDS_UNITID)))
check(all(names(IPEDS_UNITID) %in% PUBLIC_INSTITUTIONS$institution), "Every UNITID maps to a PSEO institution code in config.R")
check(setequal(names(IPEDS_UNITID), unique(panel$institution)), "IPEDS schools are exactly the PSEO schools with bachelor's data")
say(""); say("2. LOGIC")
gap <- max(abs(yearly$parts - yearly$total))
check(gap == 0, sprintf("State lines sum to the reported total in every school-year (max gap %s)", format(gap)))
unk <- max(yearly$unknown / yearly$total)
check(unk < 0.05, sprintf("Residence unknown is under 5%% of freshmen everywhere (max %s)", pct(unk, 1)))
check(all(yearly$total > 0), "Every school-year has freshmen")
say(""); say("3. MATCHING ENTERING CLASSES TO PSEO COHORTS")
for (L in OOS_LAGS) {
  m <- cohort_oos(filled, cohorts, L)
  short <- filter(m, n_entry_years < 3)
  say(sprintf("  Lag %d: cohort %d-%d <- entering %s ... cohort %d-%d <- entering %s%s", L,
              cohorts[1], cohorts[1] + 2, m$entry_years[m$grad_cohort == cohorts[1]][1],
              max(cohorts), max(cohorts) + 2, m$entry_years[m$grad_cohort == max(cohorts)][1],
              if (nrow(short)) sprintf("  (%d cells use fewer than 3 entering years: IPEDS starts in %d)",
                                       nrow(short), min(filled$year)) else ""))
}
say(""); say("4. PANEL")
say(sprintf("  %d school x cohort cells (%d schools x %d cohorts; USC Beaufort has no %d-%d bachelor's cohort)",
            nrow(panel), length(unique(panel$institution)), length(cohorts), cohorts[1], cohorts[1] + 2))
check(all(!is.na(panel$y1_tsi)), "Y1 TSI available in every cell")
say("")
say(if (fails == 0) "ALL CHECKS PASSED" else sprintf("%d CHECK(S) FAILED -- investigate before using tables", fails))
writeLines(out, OOS_CHECKS_FILE); cat(out, sep = "\n")
if (fails > 0) stop("Out-of-state checks failed; see ", OOS_CHECKS_FILE)

# ---- Estimates ----------------------------------------------------------------
with_x <- function(lags, def = "all") {
  inner_join(panel, cohort_oos(filled, cohorts, lags, def) %>% rename(x = oos), by = c("institution", "grad_cohort"))
}
base_d <- with_x(OOS_BASE_LAG)
message("Estimating (wild bootstrap, ", format(N_BOOT, big.mark = ","), " draws per specification) ...")
base <- estimate(base_d)
specs <- list(
  spec_row("Main", base, as.character(OOS_BASE_LAG), "Y1 TSI", "All freshmen", "Employed graduates"),
  spec_row("Unweighted", estimate(base_d, weight = NULL), as.character(OOS_BASE_LAG), "Y1 TSI", "All freshmen", "None")
)
for (L in setdiff(OOS_LAGS, OOS_BASE_LAG))
  specs[[length(specs) + 1]] <- spec_row(sprintf("Lag %d", L), estimate(with_x(L)), as.character(L), "Y1 TSI", "All freshmen", "Employed graduates")
specs[[length(specs) + 1]] <- spec_row("Lags 4-6 pooled", estimate(with_x(4:6)), "4-6", "Y1 TSI", "All freshmen", "Employed graduates")
specs[[length(specs) + 1]] <- spec_row("Recent high-school graduates", estimate(with_x(OOS_BASE_LAG, "hs")),
                                       as.character(OOS_BASE_LAG), "Y1 TSI", "Recent HS graduates", "Employed graduates")
specs[[length(specs) + 1]] <- spec_row("Domestic only", estimate(with_x(OOS_BASE_LAG, "domestic")),
                                       as.character(OOS_BASE_LAG), "Y1 TSI", "Excluding foreign", "Employed graduates")
specs[[length(specs) + 1]] <- spec_row("Five years out", estimate(base_d, outcome = "y5_tsi", weight = "y5_emp"),
                                       as.character(OOS_BASE_LAG), "Y5 TSI", "All freshmen", "Employed graduates (Y5)")
o03 <- bind_rows(specs)

# Leave one school out
order <- panel %>% group_by(inst_name) %>% summarise(n = sum(y1_emp)) %>% arrange(desc(n)) %>% pull(inst_name)
o04 <- bind_rows(lapply(order, function(nm) {
  e <- estimate(filter(base_d, inst_name != nm), boot = nm == "USC Columbia")
  tibble::tibble(`School dropped` = nm, `Beta (TSI per unit OOS share)` = e$b,
                 `Effect of +10 pts OOS share (pct pts of TSI)` = 10 * e$b, `CR1 std. error` = e$se,
                 `p-value, t(G-1)` = e$p_t, `p-value, wild cluster bootstrap` = e$p_boot,
                 `95% CI low` = e$lo, `95% CI high` = e$hi, `School x cohort cells` = e$N)
}))

# Panel sheet
o02 <- base_d %>% mutate(.o = match(inst_name, order)) %>% arrange(.o, grad_cohort) %>%
  transmute(Institution = inst_name, `PSEO cohort` = cohort, `Matched entering years` = entry_years,
            `OOS share of entering freshmen` = x, `Y1 employed` = y1_emp, `Y1 TSI` = y1_tsi,
            `Y5 employed` = y5_emp, `Y5 TSI` = y5_tsi)

# Out-of-state share by reported entry year (wide)
o01 <- yearly %>% mutate(inst_name = factor(inst_name, levels = order)) %>% arrange(inst_name, year) %>%
  select(inst_name, year, oos_share) %>% tidyr::pivot_wider(names_from = year, values_from = oos_share) %>%
  mutate(inst_name = as.character(inst_name))
pubrow <- yearly %>% group_by(year) %>% summarise(v = sum(total - sc - unknown) / sum(total - unknown))
o01 <- bind_rows(o01, tibble::as_tibble(as.list(setNames(pubrow$v, pubrow$year))) %>%
                   mutate(inst_name = "All public universities (pooled freshmen)"))
yrs <- as.character(sort(unique(yearly$year)))
o01[[sprintf("Change %s%s%s (pct pts)", yrs[1], ARROW, yrs[length(yrs)])]] <- 100 * (o01[[yrs[length(yrs)]]] - o01[[yrs[1]]])
fr <- yearly %>% group_by(inst_name) %>% summarise(f = mean(total))
o01[["Average first-time freshmen per year"]] <- fr$f[match(o01$inst_name, fr$inst_name)]
o01 <- rename(o01, `Institution (out-of-state share of first-time freshmen)` = inst_name)

# Long differences (first vs latest cohort each school has), for the chart and the counterfactual
ld <- base_d %>% group_by(inst_name) %>% arrange(grad_cohort) %>%
  summarise(c0 = first(cohort), c1 = last(cohort), x0 = first(x), x1 = last(x),
            t0 = first(y1_tsi), t1 = last(y1_tsi), e1 = last(y1_emp)) %>%
  transmute(Institution = inst_name, `First cohort` = c0, `Latest cohort` = c1,
            `OOS share, first` = x0, `OOS share, latest` = x1, `Change in OOS share (pct pts)` = 100 * (x1 - x0),
            `Y1 TSI, first` = t0, `Y1 TSI, latest` = t1, `Change in Y1 TSI (pct pts)` = 100 * (t1 - t0),
            `Y1 employed, latest` = e1) %>%
  arrange(match(Institution, order))

# USC counterfactual
first_c <- as.character(cohorts[1]); last_c <- as.character(max(cohorts))
usc <- filter(base_d, inst_name == "USC Columbia")
u0 <- filter(usc, grad_cohort == first_c); u1 <- filter(usc, grad_cohort == last_c)
dx <- u1$x - u0$x; dtsi <- u1$y1_tsi - u0$y1_tsi
lastrow <- filter(panel, grad_cohort == last_c); firstrow <- filter(panel, grad_cohort == first_c)
pub_last  <- sum(lastrow$y1_tsi * lastrow$y1_emp) / sum(lastrow$y1_emp)
pub_first <- sum(firstrow$y1_tsi * firstrow$y1_emp) / sum(firstrow$y1_emp)
no_usc <- estimate(filter(base_d, inst_name != "USC Columbia"), boot = FALSE)
scenarios <- list(
  list(label = "Regression, all 12 schools", b = base$b),
  list(label = "Regression without USC (out-of-sample prediction for USC)", b = no_usc$b),
  list(label = "Regression without USC, 95% CI bound nearest zero", b = no_usc$hi * (no_usc$hi < 0)),
  list(label = sprintf("Calibrated: stay-rate gap %d pts (Oklahoma, Idaho)", round(100 * CALIBRATED_GAPS[["low"]])), b = -CALIBRATED_GAPS[["low"]]),
  list(label = sprintf("Calibrated: stay-rate gap %d pts (Maryland)", round(100 * CALIBRATED_GAPS[["high"]])), b = -CALIBRATED_GAPS[["high"]]))
o05 <- bind_rows(lapply(scenarios, function(sc) {
  b <- sc$b
  usc_cf <- u1$y1_tsi - b * dx
  pub_cf <- (sum(lastrow$y1_tsi * lastrow$y1_emp) - u1$y1_emp * u1$y1_tsi + u1$y1_emp * usc_cf) / sum(lastrow$y1_emp)
  tibble::tibble(Estimate = sc$label, `Beta used` = b,
                 `Implied stay-rate gap, in-state minus out-of-state (pct pts)` = -100 * b,
                 `USC OOS share, first cohort` = u0$x, `USC OOS share, latest cohort` = u1$x,
                 `Change in USC OOS share (pct pts)` = 100 * dx,
                 `USC Y1 TSI, first cohort` = u0$y1_tsi, `USC Y1 TSI, latest cohort` = u1$y1_tsi,
                 `Change in USC Y1 TSI (pct pts)` = 100 * dtsi,
                 `Change predicted by OOS share (pct pts)` = 100 * b * dx,
                 `USC Y1 TSI if OOS share had not changed` = usc_cf,
                 `Share of USC's decline explained` = (b * dx) / dtsi,
                 `Public Y1 TSI, first cohort` = pub_first, `Public Y1 TSI, latest cohort` = pub_last,
                 `Public Y1 TSI, latest, if USC OOS share had not changed` = pub_cf,
                 `Share of public decline explained` = (pub_cf - pub_last) / (pub_first - pub_last))
}))
# Back-of-envelope stay rates for USC from its first and last cohorts (assumes both rates constant)
A <- rbind(c(1 - u0$x, u0$x), c(1 - u1$x, u1$x)); usc_rates <- solve(A, c(u0$y1_tsi, u1$y1_tsi))

sheets <- list("O00 Out-of-state notes" = NOTES, "O01 OOS share by entry year" = o01, "O02 Panel" = o02,
               "O03 Regressions" = o03, "O04 Leave one school out" = o04, "O05 USC counterfactual" = o05,
               "O06 Long differences" = ld)
add_sheets(sheets, TABLES_FILE)

message("Saving charts to ", CHART_DIR)
c11_oos_trend(filled)
c12_long_difference(ld, base$b)
c13_usc_counterfactual(base_d, -CALIBRATED_GAPS[["low"]], no_usc$b)

# Console summary
cat("\nTSI ON OUT-OF-STATE SHARE (school and cohort fixed effects)\n")
for (i in seq_len(nrow(o03)))
  cat(sprintf("  %-30s beta %6.3f  (SE %.3f)  p_t %.3f  p_boot %.3f  N %d\n", o03$Specification[i],
              o03$`Beta (TSI per unit OOS share)`[i], o03$`CR1 std. error`[i], o03$`p-value, t(G-1)`[i],
              o03$`p-value, wild cluster bootstrap`[i], o03$`School x cohort cells`[i]))
cat(sprintf("\nUSC Columbia: OOS share %s -> %s, Y1 TSI %s -> %s (%.1f pts)\n", pct(u0$x), pct(u1$x), pct(u0$y1_tsi), pct(u1$y1_tsi), 100 * dtsi))
for (i in seq_len(nrow(o05)))
  cat(sprintf("  %-62s gap %4.0f pts -> explains %5.1f pts = %s of USC's decline; %s of the public decline\n", o05$Estimate[i],
              o05$`Implied stay-rate gap, in-state minus out-of-state (pct pts)`[i], -o05$`Change predicted by OOS share (pct pts)`[i],
              pct(o05$`Share of USC's decline explained`[i]), pct(o05$`Share of public decline explained`[i])))
cat(sprintf("  Back-of-envelope USC stay rates (first vs last cohort): in-state entrants %s, out-of-state entrants %s\n",
            pct(usc_rates[1]), pct(usc_rates[2])))
cat("Added", length(sheets), "sheets to", TABLES_FILE, "\n")
