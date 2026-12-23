# =============================================================================
# 02_build_tables.R -- build every Talent Stickiness Index (TSI) table.
#
# Input : data/saved_data/pseof_sc_bachelors_prepared.csv   (made by 01_prepare_data.R)
# Output: data/saved_data/sc_tsi_tables.xlsx                 (README sheet + one sheet per table)
#
# THE MEASURE
#   TSI = graduates employed in South Carolina / graduates employed anywhere in the US
#   measured 1, 5 and 10 years after graduation (Y1, Y5, Y10).
#
# TWO WAYS TO POOL COHORTS (both are reported)
#   Pooled ("Arizona method"): every cohort available at each horizon. Y1 includes 2001-2021
#       graduates but Y10 only 2001-2012 graduates, so Y1 vs Y10 compares different people.
#   Same graduates: only cohorts observed at every horizon being compared (2001-2012 for
#       Y1/Y5/Y10). Changes over time then reflect what the same graduates did.
#
# WHY PUBLIC TOTALS ARE BUILT FROM INSTITUTION TABLES
#   Census's statewide tables include private colleges. Public-only numbers are sums of the
#   institution-level tables over the public universities. 01_prepare_data.R verified that
#   those tables are unsuppressed for these schools, so the sums are exact, not estimates.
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

H      <- HORIZONS
EMP    <- setNames(paste0(H, "_grads_emp"), H)
INS    <- setNames(paste0(H, "_grads_emp_instate"), H)
NME    <- setNames(paste0(H, "_grads_nme"), H)
COUNTS <- unname(c(EMP, INS))
FOCAL  <- FOCAL_SECTORS
ARROW  <- "\u2192"   # right arrow, used in column names like "Y1->Y10"
PM     <- "\u00b1"   # plus-minus sign

# =============================================================================
# 1. BUILDING BLOCKS
# =============================================================================
`%p%`  <- function(a, b) paste0(a, b)                                    # paste shortcut
sum_na <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)  # NA only if all NA
pp     <- function(x) round(100 * x, 1)                                     # 0.62 -> 0.55 = -7.0
naics  <- function(code) unname(NAICS[code])
up     <- toupper

load_data <- function() {
  df <- read_csv(PREPARED_FILE, col_types = cols(.default = col_character())) %>%
    mutate(agg_level_pseo = as.integer(agg_level_pseo),
           across(all_of(unname(c(EMP, INS, NME))), as.numeric))
  # Keep only public institutions that actually have published bachelor's data
  # (drops Greenville Tech, whose tiny bachelor's program is fully suppressed).
  inst  <- filter(df, agg_level_pseo == AGG[["inst"]], inst_level == "I")
  valid <- inst$institution[!is.na(inst[[EMP[["y1"]]]])]
  filter(df, inst_level == "S" | institution %in% valid)
}

# Rows of one pre-built Census table (see AGG in config.R)
tab <- function(df, name) {
  want <- if (startsWith(name, "state")) "S" else "I"
  filter(df, agg_level_pseo == AGG[[name]], inst_level == want)
}

# TSI, an indicative 95% margin, and a small-cell flag for each horizon
add_tsi <- function(t) {
  for (h in H) {
    if (!EMP[[h]] %in% names(t)) next
    n <- t[[EMP[[h]]]]; k <- t[[INS[[h]]]]; p <- k / n
    t[[paste0(h, "_tsi")]] <- p
    # Binomial margin: a rough guide to how much a share could move by chance.
    # PSEO counts also carry Census noise infusion, so treat small cells with caution.
    t[[paste0(h, "_moe")]] <- 1.96 * sqrt(p * (1 - p) / n)
    t[[paste0(h, "_small")]] <- !is.na(n) & n < MIN_N
  }
  t
}

# Sum counts over public institutions (and anything not in `by`), then add TSI
total <- function(t, by = NULL) {
  cols <- intersect(COUNTS, names(t))
  out <- if (length(by)) {
    t %>% group_by(across(all_of(by))) %>% summarise(across(all_of(cols), sum_na), .groups = "drop")
  } else {
    t %>% summarise(across(all_of(cols), sum_na))
  }
  add_tsi(out)
}

# TSI using only cohorts observed at every horizon in `horizons` (same graduates)
same_grads <- function(t_cohort, by, horizons) {
  t_cohort <- filter(t_cohort, cohort != "All cohorts")
  emp_cols <- unname(EMP[horizons])
  avail <- t_cohort %>% group_by(cohort) %>% summarise(across(all_of(emp_cols), sum_na))
  keep  <- sort(avail$cohort[complete.cases(avail[, emp_cols])])
  sub   <- filter(t_cohort, cohort %in% keep)
  cols  <- c(emp_cols, unname(INS[horizons]))
  out <- if (length(by)) {
    sub %>% group_by(across(all_of(by))) %>% summarise(across(all_of(cols), sum_na), .groups = "drop")
  } else {
    sub %>% summarise(across(all_of(cols), sum_na))
  }
  out <- add_tsi(out)
  last <- keep[length(keep)]
  out[["cohorts used"]] <- if (length(keep)) paste0(substr(keep[1], 1, 4), "-", substr(last, nchar(last) - 3, nchar(last))) else ""
  out
}

# Rename columns to readable labels and order them: ids first, then per horizon
pretty_tab <- function(t, ids, horizons = H, prefix = "",
                       parts = c("emp", "ins", "tsi", "moe", "small")) {
  labels <- c(emp = "employed", ins = "in SC", tsi = "TSI", moe = PM %p% "95%", small = "small cell")
  out <- tibble::as_tibble(setNames(lapply(names(ids), function(n) t[[n]]), unname(ids)))
  for (h in horizons) for (p in parts) {
    col <- switch(p, emp = EMP[[h]], ins = INS[[h]], paste0(h, "_", p))
    if (col %in% names(t)) out[[paste0(prefix, up(h), " ", labels[[p]])]] <- t[[col]]
  }
  out
}
collapse_sum <- function(t) add_tsi(summarise(t, across(all_of(intersect(COUNTS, names(t))), sum_na)))

# =============================================================================
# 2. TABLES
# =============================================================================
t01_headline <- function(df) {
  inst   <- tab(df, "inst")
  pooled <- total(inst)
  same   <- same_grads(tab(df, "inst_cohort"), NULL, H)
  state  <- add_tsi(tab(df, "state"))
  row <- function(label, t, cohorts) {
    r <- list(Group = label, Cohorts = cohorts)
    for (h in H) r[[up(h) %p% " TSI"]]      <- t[[h %p% "_tsi"]][1]
    for (h in H) r[[up(h) %p% " employed"]] <- t[[EMP[[h]]]][1]
    for (h in H) r[[up(h) %p% " " %p% PM %p% "95%"]] <- t[[h %p% "_moe"]][1]
    tibble::as_tibble(r)
  }
  az <- list(Group = "Arizona public universities (published report)", Cohorts = "2004-2021, pooled")
  for (h in H) az[[up(h) %p% " TSI"]] <- ARIZONA_TSI[[h]]
  out <- bind_rows(
    row("SC public universities, pooled (Arizona method)", pooled, "Y1: 2001-2021, Y5: 2001-2018, Y10: 2001-2012"),
    row("SC public universities, same graduates", same, same[["cohorts used"]][1]),
    row("All SC institutions incl. private (context)", state, "Y1: 2001-2021, Y5: 2001-2018, Y10: 2001-2012"),
    tibble::as_tibble(az))
  # Share of graduates who are in the denominator at all (have a covered job)
  for (h in H) {
    e <- sum(inst[[EMP[[h]]]]); n <- sum(inst[[NME[[h]]]])
    col <- up(h) %p% " share of grads with a covered job"
    out[[col]] <- NA_real_
    out[[col]][1] <- e / (e + n)
  }
  out
}

t02_institutions <- function(df) {
  inst   <- tab(df, "inst")
  pooled <- add_tsi(inst)
  same   <- same_grads(tab(df, "inst_cohort"), "institution", H)
  s      <- same[match(pooled$institution, same$institution), ]
  out <- pretty_tab(pooled, c(inst_name = "Institution", inst_group = "Group"), parts = c("emp", "tsi"))
  out[["Y1 " %p% PM %p% "95%"]] <- pooled$y1_moe
  for (h in H) out[["Same grads " %p% up(h) %p% " TSI"]] <- s[[h %p% "_tsi"]]
  out[["Same grads Y1" %p% ARROW %p% "Y10 change (pct pts)"]] <- pp(s$y10_tsi - s$y1_tsi)
  out[["Share of public grads (Y1)"]] <- inst$y1_grads_emp / sum(inst$y1_grads_emp)
  out[["Share of grads with a covered job (Y1)"]] <- inst$y1_grads_emp / (inst$y1_grads_emp + inst$y1_grads_nme)
  out <- arrange(out, desc(.data[["Y1 employed"]]))

  tot <- total(inst); st <- same_grads(tab(df, "inst_cohort"), NULL, H)
  r <- list(Institution = "All public universities", Group = "")
  for (h in H) {
    r[[up(h) %p% " employed"]] <- tot[[EMP[[h]]]][1]
    r[[up(h) %p% " TSI"]] <- tot[[h %p% "_tsi"]][1]
    r[["Same grads " %p% up(h) %p% " TSI"]] <- st[[h %p% "_tsi"]][1]
  }
  r[["Y1 " %p% PM %p% "95%"]] <- tot$y1_moe[1]
  r[["Same grads Y1" %p% ARROW %p% "Y10 change (pct pts)"]] <- pp(st$y10_tsi[1] - st$y1_tsi[1])
  r[["Share of public grads (Y1)"]] <- 1
  r[["Share of grads with a covered job (Y1)"]] <- sum(inst$y1_grads_emp) / (sum(inst$y1_grads_emp) + sum(inst$y1_grads_nme))
  bind_rows(out, tibble::as_tibble(r))
}

t03_cohorts <- function(df) {
  t <- total(tab(df, "inst_cohort"), "cohort") %>% filter(cohort != "All cohorts") %>% arrange(cohort)
  out <- pretty_tab(t, c(cohort = "Cohort"), parts = c("emp", "ins", "tsi", "moe"))
  out[["Y1 TSI change vs first cohort (pct pts)"]] <- pp(t$y1_tsi - t$y1_tsi[1])
  out
}

# Y1 TSI for each institution and cohort: where is the cohort-over-cohort decline coming from?
t03b_inst_by_cohort <- function(df) {
  t <- add_tsi(tab(df, "inst_cohort")) %>% filter(cohort != "All cohorts")
  order <- tab(df, "inst") %>% arrange(desc(y1_grads_emp)) %>% pull(inst_name)
  cohorts <- sort(unique(t$cohort))
  grid <- t %>% select(inst_name, cohort, y1_tsi) %>%
    tidyr::pivot_wider(names_from = cohort, values_from = y1_tsi) %>%
    mutate(inst_name = factor(inst_name, levels = order)) %>% arrange(inst_name) %>%
    mutate(inst_name = as.character(inst_name))
  grid <- grid[, c("inst_name", cohorts)]
  tot <- total(tab(df, "inst_cohort"), "cohort")
  all_row <- tibble::as_tibble(as.list(setNames(tot$y1_tsi[match(cohorts, tot$cohort)], cohorts)))
  all_row$inst_name <- "All public universities"
  grid <- bind_rows(grid, all_row)
  first <- cohorts[1]; last <- cohorts[length(cohorts)]
  grid[[sprintf("Change %s%s%s cohorts (pct pts)", substr(first, 1, 4), ARROW, substr(last, 1, 4))]] <-
    100 * (grid[[last]] - grid[[first]])
  rename(grid, `Institution (Y1 TSI by cohort)` = inst_name)
}

# How much of the drop in public Y1 TSI (first vs latest cohort) does each school explain?
# Counterfactual: keep every school's latest-cohort graduates, but give ONE school back its
# first-cohort Y1 TSI. The gain in the public rate, divided by the total drop, is that
# school's share of the decline.
t03c_cohort_counterfactual <- function(df) {
  t <- filter(tab(df, "inst_cohort"), cohort != "All cohorts")
  cohorts <- sort(unique(t$cohort)); first <- cohorts[1]; last <- cohorts[length(cohorts)]
  a <- filter(t, cohort == first); b <- filter(t, cohort == last)
  e_last <- sum(b$y1_grads_emp); i_last <- sum(b$y1_grads_emp_instate)
  actual_last <- i_last / e_last
  first_rate  <- sum(a$y1_grads_emp_instate, na.rm = TRUE) / sum(a$y1_grads_emp, na.rm = TRUE)
  drop <- first_rate - actual_last
  rows <- lapply(seq_len(nrow(b)), function(j) {
    name <- b$inst_name[j]; ai <- match(name, a$inst_name)
    r_first <- a$y1_grads_emp_instate[ai] / a$y1_grads_emp[ai]
    cf <- (i_last - b$y1_grads_emp_instate[j] + b$y1_grads_emp[j] * r_first) / e_last
    r <- list(Institution = name)
    r[[sprintf("Y1 TSI, %s cohort", first)]] <- r_first
    r[[sprintf("Y1 TSI, %s cohort", last)]]  <- b$y1_grads_emp_instate[j] / b$y1_grads_emp[j]
    r[[sprintf("Share of public grads, %s", first)]] <- a$y1_grads_emp[ai] / sum(a$y1_grads_emp, na.rm = TRUE)
    r[[sprintf("Share of public grads, %s", last)]]  <- b$y1_grads_emp[j] / e_last
    r[[sprintf("Public Y1 TSI (%s) if this school kept its %s rate", last, first)]] <- cf
    r[["Share of the public decline explained"]] <- (cf - actual_last) / drop
    tibble::as_tibble(r)
  })
  out <- bind_rows(rows) %>% arrange(desc(.data[["Share of the public decline explained"]]))
  tr <- list(Institution = "All public universities")
  tr[[sprintf("Y1 TSI, %s cohort", first)]] <- first_rate
  tr[[sprintf("Y1 TSI, %s cohort", last)]]  <- actual_last
  bind_rows(out, tibble::as_tibble(tr))
}

# Pooled and same-graduates TSI for every sector (public universities)
sector_frames <- function(df) {
  list(pooled = total(tab(df, "inst_industry"), "industry"),
       same   = same_grads(tab(df, "inst_industry_cohort"), "industry", H))
}

dew_cols <- function(codes) {
  d <- filter(DEW_PROJECTIONS, industry %in% codes)
  if (!nrow(d)) return(list(`DEW jobs 2024` = NA_real_, `DEW jobs 2034` = NA_real_,
                            `DEW new jobs 2024-34` = NA_real_, `DEW growth 2024-34` = NA_real_))
  base <- sum(d$dew_base_2024); proj <- sum(d$dew_proj_2034)
  list(`DEW jobs 2024` = base, `DEW jobs 2034` = proj, `DEW new jobs 2024-34` = proj - base,
       `DEW growth 2024-34` = proj / base - 1)
}

t04_all_sectors <- function(df) {
  sf <- sector_frames(df); pooled <- sf$pooled; same <- sf$same
  tot_y1 <- sum(pooled$y1_grads_emp); tot_y5 <- sum(pooled$y5_grads_emp)
  rows <- lapply(seq_len(nrow(pooled)), function(j) {
    r <- pooled[j, ]; code <- r$industry; s <- same[same$industry == code, ]
    d <- list(NAICS = code, Sector = naics(code), `Focal sector` = if (code %in% FOCAL) "Yes" else "")
    for (h in H) d[[up(h) %p% " TSI"]] <- r[[h %p% "_tsi"]]
    for (h in H) d[["Same grads " %p% up(h) %p% " TSI"]] <- s[[h %p% "_tsi"]]
    d[["Same grads Y1" %p% ARROW %p% "Y10 change (pct pts)"]] <- pp(s$y10_tsi - s$y1_tsi)
    for (h in H) d[[up(h) %p% " employed"]] <- r[[EMP[[h]]]]
    d[["Share of public grads (Y1)"]] <- r$y1_grads_emp / tot_y1
    d[["Share of public grads (Y5)"]] <- r$y5_grads_emp / tot_y5
    d[["Y5 " %p% PM %p% "95%"]] <- r$y5_moe
    d[["Small cell (same grads)"]] <- min(sapply(H, function(h) s[[EMP[[h]]]])) < MIN_N
    tibble::as_tibble(c(d, dew_cols(code)))
  })
  bind_rows(rows) %>% arrange(desc(`Y5 TSI`))
}

t05_focal_summary <- function(df) {
  sf <- sector_frames(df); pooled <- sf$pooled; same <- sf$same
  others <- setdiff(pooled$industry, FOCAL)
  groups <- c(setNames(lapply(FOCAL, identity), naics(FOCAL)),
              list(`Four focal sectors combined` = FOCAL, `All other sectors` = others,
                   `All sectors` = pooled$industry))
  tot_y1 <- sum(pooled$y1_grads_emp)
  rows <- lapply(names(groups), function(label) {
    codes <- groups[[label]]
    p <- collapse_sum(filter(pooled, industry %in% codes))
    s <- collapse_sum(filter(same, industry %in% codes))
    d <- list(Sector = label)
    for (h in H) d[[up(h) %p% " TSI"]] <- p[[h %p% "_tsi"]]
    for (h in H) d[["Same grads " %p% up(h) %p% " TSI"]] <- s[[h %p% "_tsi"]]
    d[["Same grads Y1" %p% ARROW %p% "Y5 change (pct pts)"]]  <- pp(s$y5_tsi - s$y1_tsi)
    d[["Same grads Y1" %p% ARROW %p% "Y10 change (pct pts)"]] <- pp(s$y10_tsi - s$y1_tsi)
    for (h in H) d[[up(h) %p% " employed"]] <- p[[EMP[[h]]]]
    d[["Share of public grads (Y1)"]] <- p$y1_grads_emp / tot_y1
    d[["Y5 " %p% PM %p% "95%"]] <- p$y5_moe
    dew <- if (label == "All sectors") {
      list(`DEW jobs 2024` = DEW_TOTAL[["base"]], `DEW jobs 2034` = DEW_TOTAL[["proj"]],
           `DEW new jobs 2024-34` = DEW_TOTAL[["proj"]] - DEW_TOTAL[["base"]],
           `DEW growth 2024-34` = DEW_TOTAL[["proj"]] / DEW_TOTAL[["base"]] - 1)
    } else dew_cols(codes)
    tibble::as_tibble(c(d, dew))
  })
  bind_rows(rows)
}

t06_focal_by_institution <- function(df) {
  t <- add_tsi(tab(df, "inst_industry")) %>% filter(industry %in% FOCAL) %>% mutate(Sector = naics(industry))
  allind <- add_tsi(tab(df, "inst")) %>% mutate(Sector = "All sectors")
  order <- allind %>% arrange(desc(y1_grads_emp)) %>% pull(inst_name)
  both <- bind_rows(t, allind) %>% mutate(.o = match(inst_name, order)) %>% arrange(Sector, .o)
  long <- pretty_tab(both, c(Sector = "Sector", inst_name = "Institution", inst_group = "Group"))

  # Heatmap grid (Y5, small cells blanked) and the matching counts
  sectors <- c(naics(FOCAL), "All sectors")
  grid <- function(values) {
    both %>% mutate(v = values) %>% select(inst_name, Sector, v) %>%
      tidyr::pivot_wider(names_from = Sector, values_from = v) %>%
      mutate(inst_name = factor(inst_name, levels = order)) %>% arrange(inst_name) %>%
      mutate(inst_name = as.character(inst_name)) %>%
      select(Institution = inst_name, all_of(sectors))
  }
  list(long = long,
       heat = grid(ifelse(both$y5_small, NA_real_, both$y5_tsi)),
       counts = grid(both$y5_grads_emp))
}

t07_focal_by_cohort <- function(df) {
  t <- filter(tab(df, "inst_industry_cohort"), cohort != "All cohorts")
  groups <- c(setNames(lapply(FOCAL, identity), naics(FOCAL)), list(`Four focal sectors combined` = FOCAL))
  parts <- lapply(names(groups), function(label)
    total(filter(t, industry %in% groups[[label]]), "cohort") %>% mutate(Sector = label))
  a <- total(tab(df, "inst_cohort"), "cohort") %>% mutate(Sector = "All sectors")
  out <- bind_rows(c(parts, list(a))) %>% filter(cohort != "All cohorts")
  pretty_tab(out, c(Sector = "Sector", cohort = "Cohort"), parts = c("emp", "ins", "tsi", "moe"))
}

# Split each horizon's employed graduates into SC, rest of South Atlantic, other divisions
destinations <- function(t, label) {
  g <- t %>% group_by(geography) %>% summarise(across(all_of(COUNTS), sum_na))
  rows <- list()
  for (h in H) {
    total_emp <- sum(g[[EMP[[h]]]])
    for (j in seq_len(nrow(g))) {
      div <- g$geography[j]; e <- g[[EMP[[h]]]][j]; i <- g[[INS[[h]]]][j]
      if (div == "5") {
        rows[[length(rows) + 1]] <- list(label, up(h), "South Carolina", i, total_emp)
        rows[[length(rows) + 1]] <- list(label, up(h), "Rest of South Atlantic", e - i, total_emp)
      } else {
        dname <- if (div %in% names(DIVISIONS)) DIVISIONS[[div]] else div
        rows[[length(rows) + 1]] <- list(label, up(h), dname, e, total_emp)
      }
    }
  }
  out <- tibble::tibble(Sector = sapply(rows, `[[`, 1), Horizon = sapply(rows, `[[`, 2),
                        Destination = sapply(rows, `[[`, 3), Graduates = sapply(rows, `[[`, 4),
                        `Total employed` = sapply(rows, `[[`, 5))
  mutate(out, Share = Graduates / `Total employed`)
}

t08_destinations <- function(df) {
  t <- tab(df, "inst_industry_division")
  parts <- lapply(FOCAL, function(code) destinations(filter(t, industry == code), naics(code)))
  parts <- c(parts, list(destinations(filter(t, industry %in% FOCAL), "Four focal sectors combined"),
                         destinations(tab(df, "inst_division"), "All sectors")))
  long <- bind_rows(parts)

  # Wide, chart-ready view at each horizon
  wide <- long %>% select(Horizon, Sector, Destination, Share) %>%
    tidyr::pivot_wider(names_from = Destination, values_from = Share)
  lead2 <- c("South Carolina", "Rest of South Atlantic")
  rest  <- sort(setdiff(names(wide), c("Horizon", "Sector", lead2)))
  wide[["Outside South Atlantic"]] <- rowSums(wide[, rest])
  rest  <- rest[order(-colMeans(wide[, rest]))]
  sector_order <- c(naics(FOCAL), "Four focal sectors combined", "All sectors")
  wide <- wide %>%
    select(Horizon, Sector, all_of(lead2), `Outside South Atlantic`, all_of(rest)) %>%
    arrange(factor(Horizon, levels = c("Y1", "Y5", "Y10")), factor(Sector, levels = sector_order))
  list(long = long, wide = wide)
}

# Which majors supply graduates to each focal sector, and how sticky each pipeline is
t09_feeder_majors <- function(df, top = 6) {
  t <- filter(tab(df, "inst_cip_industry"), industry %in% FOCAL)
  g <- total(t, c("industry", "cipcode"))
  out <- bind_rows(lapply(FOCAL, function(code) {
    s <- filter(g, industry == code)
    s$share <- s$y5_grads_emp / sum(s$y5_grads_emp, na.rm = TRUE)
    s <- arrange(s, desc(y5_grads_emp))
    head_ <- s[seq_len(min(top, nrow(s))), ]
    tail_ <- s[-seq_len(min(top, nrow(s))), ]
    rest <- collapse_sum(tail_)
    rest$cipcode <- "other"; rest$share <- sum(tail_$share, na.rm = TRUE)
    bind_rows(head_, rest) %>%
      mutate(Sector = naics(code),
             Major = unname(ifelse(cipcode %in% names(CIP2), CIP2[cipcode], "All other majors")))
  }))
  res <- pretty_tab(out, c(Sector = "Sector", Major = "Major (2-digit CIP)"), parts = c("emp", "tsi", "small"))
  res <- tibble::add_column(res, `Share of sector's Y5 graduates` = out$share, .after = 2)
  res
}

t10_majors <- function(df) {
  t <- total(tab(df, "inst_cip"), "cipcode") %>%
    mutate(Major = unname(ifelse(cipcode %in% names(CIP2), CIP2[cipcode], cipcode))) %>%
    arrange(desc(y1_grads_emp))
  pretty_tab(t, c(cipcode = "CIP", Major = "Major (2-digit CIP)"), parts = c("emp", "tsi", "moe", "small"))
}

# Shift-share decomposition of the change in public TSI between two horizons, same graduates.
# Aggregate TSI = sum over sectors of (sector's share of employed grads) x (sector TSI), so:
#   change = WITHIN      sum w_base * (TSI_end - TSI_base)  graduates leave SC within their sector
#          + BETWEEN     sum (w_end - w_base) * TSI_base    graduates shift toward leakier sectors
#          + INTERACTION sum (w_end - w_base) * (TSI_end - TSI_base)
# For sector-by-sector attribution, BETWEEN and INTERACTION are measured relative to the
# aggregate (TSI_base - TSI_agg_base, and dTSI - dTSI_agg). Because sector shares always sum
# to 1, this leaves the totals unchanged, but it stops a growing sector from being credited
# with raising retention just because it is growing: a sector only pulls the average down
# if it grows AND is less sticky than average.
t11_decomposition <- function(df) {
  t <- filter(tab(df, "inst_industry_cohort"), cohort != "All cohorts")
  detail <- list(); summary <- list()
  for (w in list(c("y1", "y5"), c("y1", "y10"))) {
    base <- w[1]; end <- w[2]; B <- up(base); E <- up(end)
    avail <- t %>% group_by(cohort) %>% summarise(across(all_of(unname(EMP[c(base, end)])), sum_na))
    avail <- sort(avail$cohort[complete.cases(avail)])
    g <- t %>% filter(cohort %in% avail) %>% group_by(industry) %>%
      summarise(across(all_of(unname(c(EMP[[base]], INS[[base]], EMP[[end]], INS[[end]]))), function(x) sum(x, na.rm = TRUE)))
    wb <- g[[EMP[[base]]]] / sum(g[[EMP[[base]]]]); we <- g[[EMP[[end]]]] / sum(g[[EMP[[end]]]])
    pb <- g[[INS[[base]]]] / g[[EMP[[base]]]];       pe <- g[[INS[[end]]]] / g[[EMP[[end]]]]
    agg_b <- sum(g[[INS[[base]]]]) / sum(g[[EMP[[base]]]])
    agg_e <- sum(g[[INS[[end]]]]) / sum(g[[EMP[[end]]]])
    last <- avail[length(avail)]
    cohorts_lab <- paste0(substr(avail[1], 1, 4), "-", substr(last, nchar(last) - 3, nchar(last)))
    d <- tibble::tibble(Window = B %p% ARROW %p% E, Cohorts = cohorts_lab, NAICS = g$industry,
                        Sector = naics(g$industry), `Focal sector` = ifelse(g$industry %in% FOCAL, "Yes", ""))
    d[["Share of grads at " %p% B]] <- wb
    d[["Share of grads at " %p% E]] <- we
    d[["TSI at " %p% B]] <- pb
    d[["TSI at " %p% E]] <- pe
    d[["Within (pct pts)"]]      <- 100 * wb * (pe - pb)
    d[["Between (pct pts)"]]     <- 100 * (we - wb) * (pb - agg_b)
    d[["Interaction (pct pts)"]] <- 100 * (we - wb) * ((pe - pb) - (agg_e - agg_b))
    d[["Total contribution (pct pts)"]] <- d[["Within (pct pts)"]] + d[["Between (pct pts)"]] + d[["Interaction (pct pts)"]]
    d <- arrange(d, `Total contribution (pct pts)`)
    detail[[length(detail) + 1]] <- d
    change <- 100 * (agg_e - agg_b)
    foc <- filter(d, `Focal sector` == "Yes")
    summary[[length(summary) + 1]] <- tibble::tibble(
      Window = B %p% ARROW %p% E, Cohorts = cohorts_lab,
      `Change in public TSI (pct pts)` = change,
      `Within (pct pts)` = sum(d[["Within (pct pts)"]]),
      `Between (pct pts)` = sum(d[["Between (pct pts)"]]),
      `Interaction (pct pts)` = sum(d[["Interaction (pct pts)"]]),
      `Check: parts sum to change` = abs(sum(d[["Total contribution (pct pts)"]]) - change) < 1e-6,
      `Four focal sectors' contribution (pct pts)` = sum(foc[["Total contribution (pct pts)"]]),
      `Four focal sectors' share of the change` = sum(foc[["Total contribution (pct pts)"]]) / change,
      `Four focal sectors' share of grads at base` = sum(foc[["Share of grads at " %p% B]]))
  }
  list(summary = bind_rows(summary), detail = bind_rows(detail))
}

# Recent graduates starting SC jobs each year vs DEW's projected net new jobs each year
t12_pipeline <- function(df) {
  t <- tab(df, "inst_industry_cohort")
  cohorts <- sort(unique(t$cohort[!is.na(t$y1_grads_emp) & t$cohort != "All cohorts"]))
  latest <- cohorts[length(cohorts)]
  years <- as.integer(substr(latest, nchar(latest) - 3, nchar(latest))) - as.integer(substr(latest, 1, 4)) + 1
  g <- t %>% filter(cohort == latest) %>% group_by(industry) %>%
    summarise(emp = sum(y1_grads_emp, na.rm = TRUE), ins = sum(y1_grads_emp_instate, na.rm = TRUE)) %>%
    inner_join(DEW_PROJECTIONS, by = "industry")
  per_year_jobs <- (g$dew_proj_2034 - g$dew_base_2024) / 10
  out <- tibble::tibble(NAICS = g$industry, Sector = naics(g$industry),
                        `Focal sector` = ifelse(g$industry %in% FOCAL, "Yes", ""))
  out[[sprintf("Public grads employed anywhere, per grad year (%s, Y1)", latest)]] <- g$emp / years
  out[[sprintf("Public grads employed in SC, per grad year (%s, Y1)", latest)]]   <- g$ins / years
  out[["DEW projected net new jobs per year (2024-34)"]] <- per_year_jobs
  out[["SC-employed grads per projected new job"]] <- ifelse(per_year_jobs > 0, (g$ins / years) / per_year_jobs, NA_real_)
  out[["Grads lost to other states per grad year"]] <- (g$emp - g$ins) / years
  arrange(out, `Focal sector` != "Yes", NAICS)
}

# =============================================================================
# 3. README SHEET AND EXCEL FORMATTING
# =============================================================================
README <- tibble::tribble(
  ~`Sheet / term`, ~`What it shows`,
  "T01 Headline", "Share of employed public-university bachelor's graduates working in SC at Y1/Y5/Y10: pooled, same graduates, all SC institutions, and Arizona's published figures.",
  "T02 Institutions", "TSI for each public university, pooled and same graduates, with each school's share of graduates and the share of its graduates who have a covered job.",
  "T03 Cohorts", "Public TSI by graduation cohort. Is stickiness changing over time?",
  "T03b Inst x cohort", "Y1 TSI for each institution and cohort, to see which schools drive the cohort trend.",
  "T03c Cohort decline by inst", "Counterfactual: how much of the first-to-latest-cohort drop in public Y1 TSI disappears if one school had kept its first-cohort rate.",
  "T04 All sectors", "TSI for all 20 NAICS sectors (sector of the graduate's job), with DEW 2024-34 projections. Sorted by Y5 TSI.",
  "T05 Focal summary", "The four focal sectors individually and combined, vs all other sectors and all sectors. Core table for the presentation.",
  "T06 Focal x inst", "Each focal sector at each public university (long format, all horizons).",
  "T06b Heatmap Y5", "Chart-ready grid: Y5 TSI, institutions x focal sectors. Blank = fewer than 50 employed graduates.",
  "T06c Heatmap Y5 counts", "Number of employed graduates behind each heatmap cell.",
  "T07 Focal x cohort", "Focal sectors' TSI by graduation cohort.",
  "T08 Destinations", "Where employed graduates work: SC, rest of the South Atlantic (NC, GA, VA, FL, MD, DE, DC, WV), and each other Census division.",
  "T08b Destinations wide", "Chart-ready shares by sector and horizon.",
  "T09 Feeder majors", "Top majors supplying each focal sector (by Y5 employment) and each pipeline's TSI.",
  "T10 Majors", "TSI by 2-digit major for all public graduates (all sectors).",
  "T11 Decomposition", "Shift-share: is the Y1\u2192Y5 / Y1\u2192Y10 decline driven by graduates leaving within sectors, or shifting into leakier sectors? Same graduates.",
  "T11b Decomp detail", "The decomposition sector by sector.",
  "T12 Pipeline", "Recent graduates starting SC jobs per year vs DEW's projected net new jobs per year, by sector.",
  "", "",
  "DEFINITIONS", "",
  "TSI", "Graduates employed in South Carolina / graduates employed anywhere in the US. 0 = all leave, 1 = all stay.",
  "Y1 / Y5 / Y10", "1, 5 and 10 years after graduation.",
  "Pooled", "All cohorts available at each horizon (Arizona's method). Y1 covers 2001-2021 grads, Y5 2001-2018, Y10 2001-2012.",
  "Same graduates", "Only cohorts observed at every horizon compared (2001-2012 for Y1/Y5/Y10), so changes reflect the same people.",
  "Sector", "NAICS sector of the employer at that horizon, not the graduate's major. Graduates can change sectors between horizons.",
  "\u00b195%", "Indicative binomial margin for the TSI. PSEO counts also include Census noise infusion, so small cells are less reliable.",
  "Small cell", "Fewer than 50 employed graduates. Treat the TSI as unreliable.",
  "Covered job", "A job in state unemployment-insurance or federal records. Excludes most self-employment and work abroad.",
  "Rest of South Atlantic", "Public PSEO data report out-of-state jobs only by Census division, so moves to NC, GA, VA, etc. cannot be separated.",
  "DEW projections", "SC DEW S.C. Industry Employment Projections 2024-2034. No projection is published for Public Administration. 'All other sectors' sums DEW sectors excluding Public Administration. 'All sectors' uses DEW Total All Industries.",
  "Public universities", "The 12 SC public institutions with published bachelor's data. MUSC is not in the Census SC file; technical colleges and USC 2-year campuses award no bachelor's degrees in PSEO.",
  "Source", "U.S. Census Bureau, LEHD Post-Secondary Employment Outcomes (PSEO), South Carolina flows file, release R2025Q4."
)

# Pick an Excel number format from the column name
number_format <- function(head, sheet) {
  pct_keys <- c("TSI", PM, "Share", "share", "growth", "Outside", "South", "Atlantic", "Central",
                "England", "Mountain", "Pacific")
  if (grepl("pct pts", head, fixed = TRUE)) return("0.0")
  if (grepl("per projected new job", head, fixed = TRUE)) return("0.00")
  if (sheet == "T06c Heatmap Y5 counts") return("#,##0")
  if (any(vapply(pct_keys, grepl, logical(1), x = head, fixed = TRUE)) ||
      sheet %in% c("T06b Heatmap Y5", "T03b Inst x cohort")) return("0.0%")
  if (any(vapply(c("employed", "in SC", "jobs", "Graduates", "per grad year", "per year", "Total"),
                 grepl, logical(1), x = head, fixed = TRUE))) return("#,##0")
  NULL
}

write_workbook <- function(sheets, path) {
  wb <- createWorkbook()
  header <- createStyle(textDecoration = "bold", wrapText = TRUE, valign = "top")
  for (name in names(sheets)) {
    data <- sheets[[name]]
    addWorksheet(wb, name)
    writeData(wb, name, data, headerStyle = header)
    if (name != "README") freezePane(wb, name, firstRow = TRUE)
    widths <- numeric(ncol(data))
    for (j in seq_along(data)) {
      head <- names(data)[j]; x <- data[[j]]
      fmt <- if (name == "README") NULL else number_format(head, name)
      if (!is.null(fmt) && is.numeric(x) && nrow(data) > 0)
        addStyle(wb, name, createStyle(numFmt = fmt), rows = 2:(nrow(data) + 1), cols = j, gridExpand = TRUE)
      shown <- if (is.numeric(x)) format(round(x[seq_len(min(29, length(x)))], 3)) else as.character(x)
      widths[j] <- min(max(nchar(head) * 0.9, nchar(shown), 8, na.rm = TRUE) + 2,
                       if (name == "README") 60 else 34)
    }
    if (name == "README") {
      widths[2] <- 120
      addStyle(wb, name, createStyle(textDecoration = "bold"), rows = which(data[[1]] == "DEFINITIONS") + 1, cols = 1)
    }
    setColWidths(wb, name, cols = seq_along(data), widths = widths)
  }
  saveWorkbook(wb, path, overwrite = TRUE)
}

# =============================================================================
# 4. MAIN
# =============================================================================
df  <- load_data()
t06 <- t06_focal_by_institution(df)
t08 <- t08_destinations(df)
t11 <- t11_decomposition(df)
sheets <- list(
  "README"                      = README,
  "T01 Headline"                = t01_headline(df),
  "T02 Institutions"            = t02_institutions(df),
  "T03 Cohorts"                 = t03_cohorts(df),
  "T03b Inst x cohort"          = t03b_inst_by_cohort(df),
  "T03c Cohort decline by inst" = t03c_cohort_counterfactual(df),
  "T04 All sectors"             = t04_all_sectors(df),
  "T05 Focal summary"           = t05_focal_summary(df),
  "T06 Focal x inst"            = t06$long,
  "T06b Heatmap Y5"             = t06$heat,
  "T06c Heatmap Y5 counts"      = t06$counts,
  "T07 Focal x cohort"          = t07_focal_by_cohort(df),
  "T08 Destinations"            = t08$long,
  "T08b Destinations wide"      = t08$wide,
  "T09 Feeder majors"           = t09_feeder_majors(df),
  "T10 Majors"                  = t10_majors(df),
  "T11 Decomposition"           = t11$summary,
  "T11b Decomp detail"          = t11$detail,
  "T12 Pipeline"                = t12_pipeline(df)
)
write_workbook(sheets, TABLES_FILE)

# Console summary
pc <- function(x) sprintf("%.1f%%", 100 * x)
h <- sheets[["T01 Headline"]]; f <- sheets[["T05 Focal summary"]]
cat("PUBLIC UNIVERSITIES, BACHELOR'S -- share of employed graduates working in SC\n")
for (i in seq_len(nrow(h)))
  cat(sprintf("  %-52s Y1 %s  Y5 %s  Y10 %s\n", h$Group[i], pc(h$`Y1 TSI`[i]), pc(h$`Y5 TSI`[i]), pc(h$`Y10 TSI`[i])))
cat("\nFOCAL SECTORS (same graduates, 2001-2012 cohorts)\n")
for (i in seq_len(nrow(f)))
  cat(sprintf("  %-36s Y1 %s  Y5 %s  Y10 %s   DEW growth %s\n", f$Sector[i], pc(f$`Same grads Y1 TSI`[i]),
              pc(f$`Same grads Y5 TSI`[i]), pc(f$`Same grads Y10 TSI`[i]), pc(f$`DEW growth 2024-34`[i])))
cat("\nSaved", TABLES_FILE, "\n")
