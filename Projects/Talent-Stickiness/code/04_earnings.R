# =============================================================================
# 04_earnings.R -- add graduate EARNINGS to the Talent Stickiness analysis.
#
# Input : data/raw_data/pseoe_sc.csv (or .csv.gz)             PSEO earnings file
#         data/saved_data/pseof_sc_bachelors_prepared.csv      made by 01 (employment counts)
#         data/saved_data/sc_tsi_tables.xlsx                   made by 02
# Output: data/saved_data/04_earnings_checks.txt               read this before any table
#         new "E" sheets ADDED to sc_tsi_tables.xlsx (the T sheets from 02 are not changed)
#         data/saved_data/charts/09_*.png, 10_*.png
#
# WHAT THE EARNINGS FILE CAN AND CANNOT DO
#   * It reports the 25th / 50th / 75th percentile of annual earnings for graduates with
#     a full year of covered work, in 2023 dollars, at Y1, Y5 and Y10.
#   * It is published by institution, major (2-digit CIP) and cohort only. There is NO
#     earnings table by industry or by where the job is. So we cannot compare the pay of
#     graduates who stayed in SC with those who left. Every stayer-vs-leaver statement
#     here is ACROSS groups ("schools and majors that lose more graduates earn more"),
#     never within a group.
#   * Medians cannot be added up. There is no exact "all public universities" median;
#     where a public figure is shown it is an average of school medians weighted by
#     graduates with earnings, and it is labeled as an approximation.
#
# EARNINGS-WEIGHTED TSI
#   Computed over school x major cells c (table 40 in both files):
#       weighted TSI = sum_c (employed in SC)_c x median_c / sum_c (employed anywhere)_c x median_c
#   Counts come from the flows file; the median is only a weight. It is the share of
#   graduates' earning power, rather than headcount, that works in SC. Equivalently,
#       weighted TSI = ordinary TSI x (implied average pay of SC workers / implied average of all)
#   where "implied" means each graduate is credited with their school-major median.
#   The data do not identify earnings differences within a cell by job location.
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

H     <- HORIZONS
EMP   <- setNames(paste0(H, "_grads_emp"), H)
INS   <- setNames(paste0(H, "_grads_emp_instate"), H)
MED   <- setNames(paste0(H, "_p50_earnings"), H)
P25   <- setNames(paste0(H, "_p25_earnings"), H)
P75   <- setNames(paste0(H, "_p75_earnings"), H)
NEARN <- setNames(paste0(H, "_grads_earn"), H)
ARROW <- "\u2192"
`%p%` <- function(a, b) paste0(a, b)
up    <- toupper
KEYS  <- c("institution", "cipcode", "grad_cohort")

# Weighted mean and weighted correlation (weights = employed graduates)
wmean <- function(x, w) { ok <- !is.na(x) & !is.na(w); sum(x[ok] * w[ok]) / sum(w[ok]) }
wcor  <- function(x, y, w) {
  ok <- !is.na(x) & !is.na(y) & !is.na(w); x <- x[ok]; y <- y[ok]; w <- w[ok] / sum(w[ok])
  mx <- sum(w * x); my <- sum(w * y)
  sum(w * (x - mx) * (y - my)) / sqrt(sum(w * (x - mx)^2) * sum(w * (y - my)^2))
}

# =============================================================================
# 1. READ AND CLEAN
# =============================================================================
read_earnings <- function(path) {
  raw <- read_csv(path, col_types = cols(.default = col_character()))
  raw <- mutate(raw, across(everything(), trimws))
  public_ids <- PUBLIC_INSTITUTIONS$institution
  kept <- filter(raw, degree_level == DEGREE, agg_level_pseo %in% as.character(EARN_AGG),
                 inst_level == "S" | (inst_level == "I" & institution %in% public_ids))
  list(df = kept, n_rows = nrow(raw))
}

clean_earnings <- function(df) {
  df$agg_level_pseo <- as.integer(df$agg_level_pseo)
  for (h in H) {
    # The three percentiles share one status flag; the count of graduates has its own.
    for (col in c(P25[[h]], MED[[h]], P75[[h]])) {
      x <- suppressWarnings(as.numeric(df[[col]]))
      x[df[[paste0("status_", h, "_earnings")]] != "1"] <- NA   # 5 = suppressed, -1 = not yet observable
      df[[col]] <- x
    }
    for (col in c(NEARN[[h]])) {
      x <- suppressWarnings(as.numeric(df[[col]]))
      x[df[[paste0("status_", col)]] != "1"] <- NA
      df[[col]] <- x
    }
  }
  start <- as.integer(df$grad_cohort); years <- as.integer(df$grad_cohort_years)
  df %>%
    left_join(PUBLIC_INSTITUTIONS, by = "institution") %>%
    mutate(inst_name  = ifelse(inst_level == "S", "All SC institutions", inst_name),
           inst_group = ifelse(inst_level == "S", "Statewide", inst_group),
           cip_name = unname(ifelse(cipcode %in% names(CIP2), CIP2[cipcode],
                                    ifelse(cipcode == "00", "All majors", cipcode))),
           cohort = ifelse(start == 0, "All cohorts", paste0(start, "-", start + years - 1)))
}

# Employment counts from 01 (institution, institution x major, institution x cohort)
load_flows <- function() {
  read_csv(PREPARED_FILE, col_types = cols(.default = col_character())) %>%
    mutate(agg_level_pseo = as.integer(agg_level_pseo), across(all_of(unname(c(EMP, INS))), as.numeric)) %>%
    filter(agg_level_pseo %in% c(AGG[["state"]], AGG[["inst"]], AGG[["inst_cip"]], AGG[["inst_cohort"]])) %>%
    select(agg_level_pseo, inst_level, all_of(KEYS), all_of(unname(c(EMP, INS))))
}

# One table from each file, joined on institution x major x cohort
joined <- function(e, f, name) {
  ee <- filter(e, agg_level_pseo == EARN_AGG[[name]])
  ff <- filter(f, agg_level_pseo == AGG[[name]], inst_level == if (name == "state") "S" else "I") %>%
    select(-agg_level_pseo, -inst_level)
  left_join(ee, ff, by = KEYS)
}

# =============================================================================
# 2. DATA CHECKS
# =============================================================================
run_checks <- function(e, f, valid, n_rows, path) {
  out <- character(0); fails <- 0
  say <- function(...) out <<- c(out, paste0(...))
  check <- function(ok, text) {
    if (!isTRUE(ok)) fails <<- fails + 1
    say("  [", if (isTRUE(ok)) "OK" else "CHECK FAILED", "] ", text)
  }
  fmt <- function(x) ifelse(is.na(x), "NA", formatC(x, format = "f", digits = 0, big.mark = ","))
  pc  <- function(x, d = 0) sprintf(paste0("%.", d, "f%%"), 100 * x)
  pub <- filter(e, inst_level == "I", institution %in% valid)

  say("SC TALENT STICKINESS -- EARNINGS DATA CHECKS")
  say(strrep("=", 70))
  say("Source file: ", basename(path), "  (", fmt(n_rows), " rows read; ", fmt(nrow(e)), " kept)")
  say("Kept: bachelor's (", DEGREE, "), tables ", paste(EARN_AGG, collapse = ", "),
      " (state, institution, institution x major, institution x cohort)")
  say("Dollars: ", DOLLAR_YEAR, " dollars (CPI-U), so cohorts and horizons are comparable.")
  say("Earnings are published only by state, institution, major and cohort. There is no")
  say("earnings table by industry or job location, so no sector or stayer/leaver split.")

  say(""); say("1. EARNINGS SAMPLE AT EACH PUBLIC UNIVERSITY (all cohorts)")
  say("   'with earnings' = graduates the earnings percentiles are based on")
  say("   'employed' = the TSI denominator from the flows file (employed anywhere in the US)")
  inst <- joined(pub, f, "inst") %>% arrange(desc(y1_grads_emp))
  for (i in seq_len(nrow(inst))) {
    r <- inst[i, ]
    say(sprintf("  %-22s Y1 median $%7s  with earnings %7s  employed %7s (ratio %.3f)   Y10 median $%7s", r$inst_name,
                fmt(r$y1_p50_earnings), fmt(r$y1_grads_earn), fmt(r$y1_grads_emp),
                r$y1_grads_earn / r$y1_grads_emp, fmt(r$y10_p50_earnings)))
  }
  for (h in H) {
    say(sprintf("  Public universities %s: %s graduates with earnings vs %s employed (ratio %.3f)", up(h),
                fmt(sum(inst[[NEARN[[h]]]])), fmt(sum(inst[[EMP[[h]]]])), sum(inst[[NEARN[[h]]]]) / sum(inst[[EMP[[h]]]])))
  }
  say("  The two counts are close (ratio 0.998 overall) but not identical: Census applies its own")
  say("  sample rules to earnings and adds noise to each count separately. Small schools differ")
  say("  most. This does not affect the earnings-weighted TSI, which takes every count from the")
  say("  flows file and uses each cell's median only as a weight.")
  say("  (IPEDS graduate counts in this file carry quality flags for some schools and are not used.)")

  say(""); say("2. SUPPRESSION IN EACH TABLE USED (public universities)")
  for (name in c("inst", "inst_cip", "inst_cohort")) {
    t <- filter(pub, agg_level_pseo == EARN_AGG[[name]])
    parts <- vapply(H, function(h) {
      s <- t[[paste0("status_", h, "_earnings")]]
      sprintf("%s %3d ok / %3d suppressed / %3d not yet observable", up(h), sum(s == "1"), sum(s == "5"), sum(s == "-1"))
    }, character(1))
    say(sprintf("  %-12s (%4d cells) ", name, nrow(t)), paste(parts, collapse = " | "))
  }

  say(""); say("3. LOGIC CHECKS")
  bad <- sum(vapply(H, function(h) sum(e[[P25[[h]]]] > e[[MED[[h]]]] | e[[MED[[h]]]] > e[[P75[[h]]]], na.rm = TRUE), numeric(1)))
  check(bad == 0, sprintf("25th <= median <= 75th percentile in every cell (%d violations)", bad))
  gaps <- bind_rows(lapply(H, function(h) tibble::tibble(hz = up(h), school = inst$inst_name,
                                                          g = inst[[NEARN[[h]]]] / inst[[EMP[[h]]]] - 1)))
  big <- gaps[which.max(abs(gaps$g)), ]
  say(sprintf("  [INFO] Largest school-level gap between graduates with earnings and employed: %s at %s (%+.1f%%)",
              big$school, big$hz, 100 * big$g))
  dup <- sum(duplicated(e[, c("agg_level_pseo", "inst_level", KEYS)]))
  check(dup == 0, sprintf("No duplicate cells (%d duplicates)", dup))
  check(nrow(inst) == length(valid) && all(!is.na(inst$y1_p50_earnings)),
        sprintf("All %d public universities have an unsuppressed Y1 median", length(valid)))
  check(all(!is.na(inst$y1_grads_emp)), "Every institution earnings row matches an employment row in the flows file")
  coh <- joined(pub, f, "inst_cohort")
  check(all(is.na(coh$y1_p50_earnings) | !is.na(coh$y1_grads_emp)),
        "Every institution x cohort earnings cell matches an employment cell")
  st <- joined(filter(e, inst_level == "S"), f, "state")
  check(nrow(st) == 1 && !is.na(st$y1_grads_emp), "Statewide row present in both files")

  say(""); say("4. COVERAGE OF THE EARNINGS-WEIGHTED TSI (school x major cells)")
  cells <- joined(pub, f, "inst_cip")
  for (h in H) {
    ok <- !is.na(cells[[MED[[h]]]]) & !is.na(cells[[EMP[[h]]]]) & !is.na(cells[[INS[[h]]]])
    say(sprintf("  %s: %d of %d cells usable, holding %s of employed public graduates",
                up(h), sum(ok), nrow(cells), pc(sum(cells[[EMP[[h]]]][ok]) / sum(inst[[EMP[[h]]]]), 1)))
  }
  say("  Cells drop out when Census suppresses the median (too few graduates with earnings)")
  say("  or the employment count. Check coverage before interpreting the weighted results.")

  say("")
  say(if (fails == 0) "ALL CHECKS PASSED" else sprintf("%d CHECK(S) FAILED -- investigate before using tables", fails))
  list(text = out, fails = fails)
}

# =============================================================================
# 3. TABLES
# =============================================================================


# E01: each public university's earnings distribution next to its TSI
e01_institutions <- function(e, f, valid) {
  t <- joined(filter(e, inst_level == "I", institution %in% valid), f, "inst") %>% arrange(desc(y1_grads_emp))
  row_for <- function(name, group, src) {
    r <- list(Institution = name, Group = group)
    for (h in H) {
      r[[up(h) %p% " median earnings"]] <- src[[MED[[h]]]]
      r[[up(h) %p% " 25th pct earnings"]] <- src[[P25[[h]]]]
      r[[up(h) %p% " 75th pct earnings"]] <- src[[P75[[h]]]]
    }
    for (h in H) r[[up(h) %p% " TSI"]] <- src[[INS[[h]]]] / src[[EMP[[h]]]]
    for (h in H) r[[up(h) %p% " grads with earnings"]] <- src[[NEARN[[h]]]]
    tibble::as_tibble(r)
  }
  schools <- bind_rows(lapply(seq_len(nrow(t)), function(i) row_for(t$inst_name[i], t$inst_group[i], t[i, ])))

  # Public row: counts are summed (exact); percentiles are averages of school
  # percentiles weighted by graduates with earnings (an approximation, not a true median).
  pub <- list()
  for (h in H) {
    w <- t[[NEARN[[h]]]]
    for (col in c(MED[[h]], P25[[h]], P75[[h]])) pub[[col]] <- wmean(t[[col]], w)
    for (col in c(NEARN[[h]], EMP[[h]], INS[[h]])) pub[[col]] <- sum(t[[col]])
  }
  st <- joined(filter(e, inst_level == "S"), f, "state")
  bind_rows(schools,
            row_for("All public universities (weighted average of school figures, approximate)", "", pub),
            row_for("All SC institutions incl. private (Census statewide, context)", "Statewide", st))
}

# E02: Y1 median earnings by school and cohort (wide), plus the long panel with TSI
e02_cohorts <- function(e, f, valid) {
  t <- joined(filter(e, inst_level == "I", institution %in% valid), f, "inst_cohort") %>%
    filter(cohort != "All cohorts")
  order <- joined(filter(e, inst_level == "I", institution %in% valid), f, "inst") %>%
    arrange(desc(y1_grads_emp)) %>% pull(inst_name)
  cohorts <- sort(unique(t$cohort))
  grid <- t %>% select(inst_name, cohort, y1_p50_earnings) %>%
    tidyr::pivot_wider(names_from = cohort, values_from = y1_p50_earnings) %>%
    mutate(inst_name = factor(inst_name, levels = order)) %>% arrange(inst_name) %>%
    mutate(inst_name = as.character(inst_name))
  grid <- grid[, c("inst_name", cohorts)]
  pubrow <- t %>% group_by(cohort) %>% summarise(v = wmean(y1_p50_earnings, y1_grads_earn))
  all_row <- tibble::as_tibble(as.list(setNames(pubrow$v[match(cohorts, pubrow$cohort)], cohorts)))
  all_row$inst_name <- "All public universities (weighted average, approximate)"
  grid <- bind_rows(grid, all_row)
  first <- cohorts[1]; last <- cohorts[length(cohorts)]
  # First cohort each school actually has (USC Beaufort starts later)
  firstval <- apply(grid[, cohorts], 1, function(v) v[which(!is.na(v))[1]])
  firstlab <- apply(grid[, cohorts], 1, function(v) cohorts[which(!is.na(v))[1]])
  grid[["First cohort used"]] <- firstlab
  grid[["Change in Y1 median earnings ($)"]] <- grid[[last]] - firstval
  grid[["Change in Y1 median earnings (%)"]] <- grid[[last]] / firstval - 1
  grid <- rename(grid, `Institution (Y1 median earnings by cohort)` = inst_name)

  long <- t %>%
    mutate(.o = match(inst_name, order)) %>% arrange(.o, cohort) %>%
    transmute(Institution = inst_name, Cohort = cohort,
              `Y1 employed` = y1_grads_emp, `Y1 TSI` = y1_grads_emp_instate / y1_grads_emp,
              `Y1 median earnings` = y1_p50_earnings,
              `Y5 employed` = y5_grads_emp, `Y5 TSI` = y5_grads_emp_instate / y5_grads_emp,
              `Y5 median earnings` = y5_p50_earnings)
  list(grid = grid, long = long, raw = t, cohorts = cohorts)
}

# E03: school x major cells with TSI and median earnings
e03_cells <- function(e, f, valid) {
  t <- joined(filter(e, inst_level == "I", institution %in% valid), f, "inst_cip")
  order <- joined(filter(e, inst_level == "I", institution %in% valid), f, "inst") %>%
    arrange(desc(y1_grads_emp)) %>% pull(inst_name)
  s <- t %>% mutate(.o = match(inst_name, order)) %>% arrange(.o, desc(y5_grads_emp))
  out <- transmute(s, Institution = inst_name, CIP = cipcode, `Major (2-digit CIP)` = cip_name)
  for (h in H) {
    out[[up(h) %p% " employed"]] <- s[[EMP[[h]]]]
    out[[up(h) %p% " TSI"]] <- s[[INS[[h]]]] / s[[EMP[[h]]]]
    out[[up(h) %p% " median earnings"]] <- s[[MED[[h]]]]
  }
  out[["Small cell (Y5)"]] <- !is.na(out$`Y5 employed`) & out$`Y5 employed` < MIN_N
  list(table = out, raw = t)
}

# Earnings-weighted TSI and the "implied pay" of SC workers vs others, for one set of cells
weighted_tsi <- function(cells, h) {
  emp <- cells[[EMP[[h]]]]; ins <- cells[[INS[[h]]]]; m <- cells[[MED[[h]]]]
  ok  <- !is.na(emp) & !is.na(ins) & !is.na(m)
  emp <- emp[ok]; ins <- ins[ok]; m <- m[ok]; out <- emp - ins
  list(cells = sum(ok), emp = sum(emp),
       tsi = sum(ins) / sum(emp),
       wtsi = sum(ins * m) / sum(emp * m),
       pay_sc = sum(ins * m) / sum(ins), pay_out = sum(out * m) / sum(out), pay_all = sum(emp * m) / sum(emp),
       cor = wcor(ins / emp, m, emp))
}

# E04: headline earnings-weighted TSI (school x major cells, and school level as a check)
e04_weighted <- function(e, f, valid, cells_raw) {
  inst <- joined(filter(e, inst_level == "I", institution %in% valid), f, "inst")
  rows <- lapply(H, function(h) {
    cw <- weighted_tsi(cells_raw, h); s <- weighted_tsi(inst, h)
    r <- list(Horizon = up(h))
    r[["Ordinary TSI, all public grads (= T01 pooled)"]] <- sum(inst[[INS[[h]]]]) / sum(inst[[EMP[[h]]]])
    r[["School x major cells used"]] <- cw$cells
    r[["Share of employed grads in usable cells"]] <- cw$emp / sum(inst[[EMP[[h]]]])
    r[["Ordinary TSI, usable cells"]] <- cw$tsi
    r[["Earnings-weighted TSI"]] <- cw$wtsi
    r[["Weighted minus ordinary (pct pts)"]] <- 100 * (cw$wtsi - cw$tsi)
    r[["Implied avg earnings, grads working in SC"]] <- cw$pay_sc
    r[["Implied avg earnings, grads working elsewhere"]] <- cw$pay_out
    r[["Implied pay gap, elsewhere vs SC (%)"]] <- cw$pay_out / cw$pay_sc - 1
    r[["Correlation of TSI and median earnings, cells (employment-weighted)"]] <- cw$cor
    r[["Earnings-weighted TSI, school level (check)"]] <- s$wtsi
    r[["Correlation of TSI and median earnings, 12 schools"]] <- s$cor
    tibble::as_tibble(r)
  })
  bind_rows(rows)
}

# E04b: the same calculation inside each school (across its majors)
e04b_by_school <- function(cells_raw, order) {
  out <- list()
  for (name in order) for (h in H) {
    cw <- weighted_tsi(filter(cells_raw, inst_name == name), h)
    if (cw$cells == 0) next
    out[[length(out) + 1]] <- tibble::tibble(
      Institution = name, Horizon = up(h), `Majors used` = cw$cells, `Employed grads in usable cells` = cw$emp,
      `Ordinary TSI, usable cells` = cw$tsi, `Earnings-weighted TSI` = cw$wtsi,
      `Weighted minus ordinary (pct pts)` = 100 * (cw$wtsi - cw$tsi),
      `Implied avg earnings, grads working in SC` = cw$pay_sc,
      `Implied avg earnings, grads working elsewhere` = cw$pay_out,
      `Implied pay gap, elsewhere vs SC (%)` = cw$pay_out / cw$pay_sc - 1)
  }
  bind_rows(out) %>% arrange(factor(Horizon, levels = up(H)), match(Institution, order))
}

# E05: across cohorts, did schools whose Y1 TSI fell more see pay rise more?
e05_cohort_change <- function(raw, cohorts) {
  first <- cohorts[1]; last <- cohorts[length(cohorts)]
  a <- raw %>% group_by(inst_name) %>% arrange(cohort) %>% filter(!is.na(y1_p50_earnings)) %>%
    summarise(c0 = first(cohort), tsi0 = first(y1_grads_emp_instate / y1_grads_emp), pay0 = first(y1_p50_earnings),
              c1 = last(cohort), tsi1 = last(y1_grads_emp_instate / y1_grads_emp), pay1 = last(y1_p50_earnings),
              emp1 = last(y1_grads_emp))
  out <- a %>% transmute(Institution = inst_name, `First cohort` = c0, `Latest cohort` = c1,
                         `Y1 TSI, first` = tsi0, `Y1 TSI, latest` = tsi1,
                         `Change in Y1 TSI (pct pts)` = 100 * (tsi1 - tsi0),
                         `Y1 median earnings, first` = pay0, `Y1 median earnings, latest` = pay1,
                         `Change in Y1 median earnings (%)` = pay1 / pay0 - 1,
                         `Y1 employed, latest` = emp1) %>%
    arrange(`Change in Y1 TSI (pct pts)`)
  attr(out, "cor") <- wcor(out$`Change in Y1 TSI (pct pts)`, out$`Change in Y1 median earnings (%)`, out$`Y1 employed, latest`)
  out
}

# =============================================================================
# 4. NOTES SHEET AND EXCEL OUTPUT (adds sheets; never edits the T sheets)
# =============================================================================
NOTES <- tibble::tribble(
  ~`Sheet / term`, ~`What it shows`,
  "E01 Earnings by inst", "Each public university's 25th / median / 75th percentile annual earnings at Y1, Y5, Y10, next to its TSI. Cohorts pooled, as in T02.",
  "E02 Earnings x cohort", "Y1 median earnings by school and graduation cohort, and the change from each school's first to its latest cohort.",
  "E02b Inst x cohort long", "The school x cohort panel: employed graduates, TSI and median earnings at Y1 and Y5.",
  "E03 Major cells", "Every school x 2-digit major cell: employed graduates, TSI and median earnings at each horizon.",
  "E04 Earnings-weighted TSI", "Headline: the share of graduates' earning power (not headcount) working in SC, vs the ordinary TSI.",
  "E04b Weighted TSI by school", "The same calculation inside each school, across its majors.",
  "E05 Cohort change", "Did the schools whose Y1 TSI fell the most see Y1 pay rise the most? First vs latest cohort.",
  "", "",
  "DEFINITIONS", "",
  "Earnings", "Annual earnings of graduates with a full year of covered work, from all covered jobs, in " %p% DOLLAR_YEAR %p% " dollars (CPI-U). Graduates without a full year of work are not in the earnings sample.",
  "Median / 25th / 75th pct", "Percentiles of that earnings distribution, as published by Census. Medians cannot be added, so public-wide figures are averages of school medians weighted by graduates with earnings, and are approximations.",
  "No sector or location split", "Census publishes earnings only by school, major and cohort. Earnings cannot be split by industry, or into graduates who work in SC vs elsewhere.",
  "Earnings-weighted TSI", "Sum over school x major cells of (employed in SC x cell median) / sum of (employed anywhere x cell median). Counts from the flows file; the median is only a weight.",
  "Implied avg earnings", "Average pay if each graduate earns their school-major median. It reflects WHICH programs stay or leave, not what individual stayers and leavers earn.",
  "Interpretation", "The calculation gives stayers and leavers the same weight within each cell. Earnings by location are unobserved, so the direction of any bias is unknown.",
  "Correlation", "Pearson correlation weighted by employed graduates. Descriptive only.",
  "Source", "U.S. Census Bureau, LEHD Post-Secondary Employment Outcomes (PSEO), South Carolina earnings and flows files, release R2025Q4."
)

earn_format <- function(head) {
  if (grepl("pct pts", head, fixed = TRUE)) return("0.0")
  if (grepl("Correlation", head, fixed = TRUE)) return("0.00")
  if (grepl("(%)", head, fixed = TRUE)) return("0.0%")
  if (grepl("earnings", head, fixed = TRUE) && !grepl("grads with earnings", head, fixed = TRUE) &&
      !grepl("share of grads", head, fixed = TRUE)) return("$#,##0")
  if (grepl("^\\d{4}-\\d{4}$", head)) return("$#,##0")
  if (any(vapply(c("TSI", "Share", "share"), grepl, logical(1), x = head, fixed = TRUE))) return("0.0%")
  if (any(vapply(c("employed", "grads", "cells", "used"), grepl, logical(1), x = head, fixed = TRUE))) return("#,##0")
  NULL
}

add_sheets <- function(sheets, path) {
  wb <- loadWorkbook(path)
  header <- createStyle(textDecoration = "bold", wrapText = TRUE, valign = "top")
  for (name in names(sheets)) {
    if (name %in% names(wb)) removeWorksheet(wb, name)      # safe to re-run
    data <- sheets[[name]]
    addWorksheet(wb, name)
    writeData(wb, name, data, headerStyle = header)
    notes <- name == "E00 Earnings notes"
    if (!notes) freezePane(wb, name, firstRow = TRUE)
    widths <- numeric(ncol(data))
    for (j in seq_along(data)) {
      head <- names(data)[j]; x <- data[[j]]
      fmt <- if (notes) NULL else earn_format(head)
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
# 5. CHARTS (same style tokens as 03_make_charts.R)
# =============================================================================
SURFACE <- "#ffffff"
INK <- "#0b0b0b"; INK2 <- "#52514e"; MUTED <- "#898781"
GRID <- "#e1e0d9"; AXIS <- "#c3c2b7"
BLUE <- "#2a78d6"; CONTEXT <- "#c3c2b7"
SOURCE <- paste("Source: U.S. Census Bureau, Post-Secondary Employment Outcomes (PSEO), SC earnings and flows files;",
                "bachelor's graduates of SC public universities.")
TXT <- 10.5 / .pt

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
  t
}
save_chart <- function(p, name) {
  dir.create(CHART_DIR, showWarnings = FALSE, recursive = TRUE)
  ggsave(file.path(CHART_DIR, name), p, width = 11, height = 6.19, dpi = 200, bg = SURFACE)
  message("  ", name)
}
pct <- function(v, digits = 0) sprintf(paste0("%.", digits, "f%%"), 100 * v)

# 9. Each school's Y5 median earnings vs its Y5 TSI
c9_earnings_vs_tsi <- function(e01, r) {
  d <- e01 %>% filter(Group != "", Group != "Statewide") %>%
    transmute(inst = Institution, x = `Y5 median earnings`, y = `Y5 TSI`, n = `Y5 grads with earnings`,
              usc = inst == "USC Columbia")
  # Label offsets in points (dx, dy) and alignment, tuned for legibility
  off <- tibble::tribble(~inst, ~dx, ~dy, ~hj,
    "USC Columbia", 18, 0, 0, "Clemson", -18, -10, 1, "College of Charleston", 14, -8, 0,
    "Coastal Carolina", 14, 0, 0, "USC Upstate", 14, 0, 0, "Winthrop", 0, -12, 0.5,
    "Francis Marion", 12, 0, 0, "USC Aiken", 10, 6, 0, "Lander", 12, 0, 0,
    "SC State", -10, 0, 1, "The Citadel", -6, 14, 1, "USC Beaufort", 10, 0, 0)
  lab <- inner_join(d, off, by = "inst") %>% mutate(lx = x + dx * 70, ly = y + dy * 0.0022)
  p <- ggplot(d, aes(x, y)) +
    geom_point(aes(size = n, fill = usc), shape = 21, colour = SURFACE, stroke = 1) +
    geom_text(data = filter(lab, !usc), aes(lx, ly, label = inst, hjust = hj), colour = INK2, size = TXT) +
    geom_text(data = filter(lab, usc), aes(lx, ly, label = inst, hjust = hj), colour = INK, fontface = "bold", size = TXT) +
    scale_fill_manual(values = c(`FALSE` = CONTEXT, `TRUE` = BLUE), guide = "none") +
    scale_size(range = c(3, 14), guide = "none") +
    scale_x_continuous(labels = scales::dollar_format(scale = 1e-3, suffix = "K"),
                       expand = expansion(mult = 0.12)) +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1), expand = expansion(mult = 0.12)) +
    labs(title = sprintf("Schools whose graduates earn more tend to keep fewer of them (r = %.2f)", r),
         subtitle = "Each dot is a public university, 5 years after graduation. Dot size = graduates with earnings.",
         x = sprintf("Median annual earnings, %d dollars", DOLLAR_YEAR), y = "Employed graduates working in SC",
         caption = paste0(SOURCE, "\nEarnings include graduates working anywhere in the US; Census does not split earnings by job location.")) +
    theme_tsi("both")
  save_chart(p, "09_earnings_vs_tsi_by_school.png")
}

# 10. Ordinary vs earnings-weighted TSI at each horizon
c10_weighted_tsi <- function(e04) {
  d <- bind_rows(
    tibble::tibble(series = "Share of graduates (ordinary TSI)", h = e04$Horizon, y = e04$`Ordinary TSI, usable cells`),
    tibble::tibble(series = "Share of graduates' earning power", h = e04$Horizon, y = e04$`Earnings-weighted TSI`)) %>%
    mutate(x = c(Y1 = 1, Y5 = 5, Y10 = 10)[h])
  cols <- c("Share of graduates (ordinary TSI)" = MUTED, "Share of graduates' earning power" = BLUE)
  gap <- e04$`Weighted minus ordinary (pct pts)`[e04$Horizon == "Y10"]
  p <- ggplot(d, aes(x, y, colour = series, fill = series)) +
    geom_line(linewidth = 1.1, lineend = "round") +
    geom_point(shape = 21, colour = SURFACE, size = 3.6, stroke = 1.2) +
    # ordinary line labeled above its points, weighted line below, so the close pair stays legible
    geom_text(data = filter(d, x == 10), aes(label = paste0(series, "  ", pct(y, 1)),
              vjust = ifelse(series == names(cols)[1], -0.3, 1.3)), hjust = 0, nudge_x = 0.45, colour = INK, size = TXT) +
    geom_text(data = filter(d, x != 10), aes(label = pct(y, 1), vjust = ifelse(series == names(cols)[1], -0.6, 1.6)),
              hjust = 1, nudge_x = -0.35, colour = INK2, size = TXT) +
    scale_colour_manual(values = cols, guide = "none") + scale_fill_manual(values = cols, guide = "none") +
    scale_x_continuous(breaks = c(1, 5, 10), labels = c("1 year", "5 years", "10 years"),
                       limits = c(-0.8, 18.5), expand = c(0, 0)) +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0.48, 0.65)) +
    labs(title = sprintf("Weighting by pay barely moves the TSI: %.1f points lower at 10 years", -gap),
         subtitle = "Share working in SC, counting each graduate once vs weighting by their school-major median earnings",
         x = "Years after graduation", y = NULL,
         caption = paste0(SOURCE, "\nWeighting assumes stayers and leavers in a school-major earn the same median, ",
                          "a proxy for earnings by location.")) +
    theme_tsi("y")
  save_chart(p, "10_earnings_weighted_tsi.png")
}

# =============================================================================
# 6. MAIN
# =============================================================================
earn_path <- EARN_CANDIDATES[file.exists(EARN_CANDIDATES)][1]
if (is.na(earn_path)) stop("Could not find pseoe_sc.csv in raw_data. Download it from\n",
                           "https://lehd.ces.census.gov/data/pseo/latest_release/sc/pseoe_sc.csv.gz")
if (!file.exists(TABLES_FILE)) stop("Run 02_build_tables.R first (", basename(TABLES_FILE), " not found).")
message("Reading ", basename(earn_path), " ...")
raw <- read_earnings(earn_path)
e   <- clean_earnings(raw$df)
f   <- load_flows()

# Same institutions as 02: public schools with published bachelor's employment data
fi    <- filter(f, agg_level_pseo == AGG[["inst"]], inst_level == "I")
valid <- fi$institution[!is.na(fi$y1_grads_emp)]

checks <- run_checks(e, f, valid, raw$n_rows, earn_path)
writeLines(checks$text, EARN_CHECKS_FILE)
cat(checks$text, sep = "\n")
if (checks$fails > 0) stop("Earnings checks failed; see ", EARN_CHECKS_FILE)

e01 <- e01_institutions(e, f, valid)
e02 <- e02_cohorts(e, f, valid)
e03 <- e03_cells(e, f, valid)
e04 <- e04_weighted(e, f, valid, e03$raw)
order <- e01$Institution[e01$Group != "" & e01$Group != "Statewide"]
e04b <- e04b_by_school(e03$raw, order)
e05 <- e05_cohort_change(e02$raw, e02$cohorts)

sheets <- list(
  "E00 Earnings notes"          = NOTES,
  "E01 Earnings by inst"        = e01,
  "E02 Earnings x cohort"       = e02$grid,
  "E02b Inst x cohort long"     = e02$long,
  "E03 Major cells"             = e03$table,
  "E04 Earnings-weighted TSI"   = e04,
  "E04b Weighted TSI by school" = e04b,
  "E05 Cohort change"           = tibble::as_tibble(e05)
)
add_sheets(sheets, TABLES_FILE)

message("Saving charts to ", CHART_DIR)
c9_earnings_vs_tsi(e01, e04$`Correlation of TSI and median earnings, 12 schools`[e04$Horizon == "Y5"])
c10_weighted_tsi(e04)

# Console summary
cat("\nEARNINGS-WEIGHTED TSI (public universities, school x major cells)\n")
for (i in seq_len(nrow(e04)))
  cat(sprintf("  %-3s ordinary %s  earnings-weighted %s  (%+.1f pts)   implied pay: SC $%s, elsewhere $%s\n",
              e04$Horizon[i], pct(e04$`Ordinary TSI, usable cells`[i], 1), pct(e04$`Earnings-weighted TSI`[i], 1),
              e04$`Weighted minus ordinary (pct pts)`[i],
              format(round(e04$`Implied avg earnings, grads working in SC`[i]), big.mark = ","),
              format(round(e04$`Implied avg earnings, grads working elsewhere`[i]), big.mark = ",")))
cat(sprintf("\nAcross schools, change in Y1 TSI vs change in Y1 pay (first to latest cohort): r = %.2f\n", attr(e05, "cor")))
cat("Added", length(sheets), "sheets to", TABLES_FILE, "\n")
