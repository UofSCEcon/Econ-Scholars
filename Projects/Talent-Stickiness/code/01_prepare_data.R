# =============================================================================
# 01_prepare_data.R -- read the raw Census PSEO flows file, keep only what this
# project needs, and check that the data behave the way the analysis assumes.
#
# Input : data/raw_data/pseof_sc.csv (or .csv.gz); institution list in config.R
# Output: data/saved_data/pseof_sc_bachelors_prepared.csv   (small, clean file used by 02)
#         data/saved_data/01_data_checks.txt                 (read this before any table)
#
# WHAT THIS SCRIPT DOES, IN ORDER
#   1. Reads the 130 MB flows file in chunks (so it runs on any laptop) and keeps:
#        - bachelor's degrees only
#        - only the Census tables listed in AGG (config.R)
#        - institution-level rows only for public institutions
#        - the statewide rows (all institutions) for context and checks
#   2. Converts counts to numbers. Any count whose Census status flag is not 1 ("OK")
#      is set to NA, so a suppressed (5) or not-yet-observable (-1) value can never
#      slip into a sum. Example of -1: the 2019-2021 cohort cannot have a 10-year outcome.
#   3. Adds readable labels (institution, industry, cohort).
#   4. Runs the data checks.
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

ID_COLS  <- c("agg_level_pseo", "inst_level", "institution", "degree_level", "cip_level",
              "cipcode", "grad_cohort", "grad_cohort_years", "geo_level", "geography",
              "ind_level", "industry")
MEASURES <- as.vector(outer(HORIZONS, c("grads_emp", "grads_emp_instate", "grads_nme"), paste, sep = "_"))

# ---- 1. Read and filter ------------------------------------------------------
read_filtered <- function(path) {
  keep_levels <- as.character(AGG)
  public_ids  <- PUBLIC_INSTITUTIONS$institution
  n_rows <- 0
  keep <- function(chunk, pos) {
    n_rows <<- n_rows + nrow(chunk)
    chunk <- mutate(chunk, across(everything(), trimws))
    filter(chunk,
           degree_level == DEGREE,
           agg_level_pseo %in% keep_levels,
           inst_level == "S" | (inst_level == "I" & institution %in% public_ids))
  }
  # Every column is read as text so codes like "05" and "00344800" keep their leading zeros.
  df <- read_csv_chunked(path, DataFrameCallback$new(keep), chunk_size = 250000,
                         col_types = cols(.default = col_character()))
  list(df = df, n_rows = n_rows)
}

clean <- function(df) {
  df$agg_level_pseo <- as.integer(df$agg_level_pseo)
  for (col in MEASURES) {
    x <- suppressWarnings(as.numeric(df[[col]]))
    x[df[[paste0("status_", col)]] != "1"] <- NA     # 1 = OK; 5 = suppressed; -1 = n/a
    df[[col]] <- x
  }
  start <- as.integer(df$grad_cohort)
  years <- as.integer(df$grad_cohort_years)
  df %>%
    left_join(PUBLIC_INSTITUTIONS, by = "institution") %>%
    mutate(
      inst_name  = ifelse(inst_level == "S", "All SC institutions", inst_name),
      inst_group = ifelse(inst_level == "S", "Statewide", inst_group),
      industry_name = unname(ifelse(industry %in% names(NAICS), NAICS[industry], "All industries")),
      cip_name = unname(ifelse(cipcode %in% names(CIP2), CIP2[cipcode],
                               ifelse(cipcode == "00", "All majors", cipcode))),
      division_name = unname(ifelse(geography %in% names(DIVISIONS), DIVISIONS[geography], "All locations")),
      # "2019" with 3-year cohorts means graduates of 2019, 2020 and 2021.
      cohort = ifelse(start == 0, "All cohorts", paste0(start, "-", start + years - 1))
    )
}

# ---- 2. Data checks ----------------------------------------------------------
run_checks <- function(df, n_rows, path) {
  out <- character(0); fails <- 0
  say <- function(...) out <<- c(out, paste0(...))
  check <- function(ok, text) {
    if (!isTRUE(ok)) fails <<- fails + 1
    say("  [", if (isTRUE(ok)) "OK" else "CHECK FAILED", "] ", text)
  }
  fmt <- function(x) ifelse(is.na(x), "NA", formatC(x, format = "f", digits = 0, big.mark = ","))
  pc  <- function(x, d = 0) sprintf(paste0("%.", d, "f%%"), 100 * x)

  pub <- filter(df, inst_level == "I")
  st  <- filter(df, inst_level == "S")
  lvl <- function(frame, name) filter(frame, agg_level_pseo == AGG[[name]])

  say("SC TALENT STICKINESS -- DATA CHECKS")
  say(strrep("=", 70))
  say("Source file: ", basename(path), "  (", fmt(n_rows), " rows read; ", fmt(nrow(df)), " kept)")
  say("Scope: degree level ", DEGREE, " (bachelor's), public institutions, focal sectors ",
      paste(NAICS[FOCAL_SECTORS], collapse = ", "))

  # -- Institutions
  say(""); say("1. PUBLIC INSTITUTIONS WITH BACHELOR'S DATA")
  tot_all <- lvl(pub, "inst") %>% arrange(desc(y1_grads_emp))
  hidden  <- filter(tot_all, is.na(y1_grads_emp))
  tot     <- filter(tot_all, !is.na(y1_grads_emp))
  for (i in seq_len(nrow(tot))) {
    r <- tot[i, ]
    say(sprintf("  %-24s Y1 employed %7s   Y5 %7s   Y10 %7s", r$inst_name,
                fmt(r$y1_grads_emp), fmt(r$y5_grads_emp), fmt(r$y10_grads_emp)))
  }
  if (nrow(hidden)) {
    say("  Bachelor's rows exist but are fully suppressed (too few graduates to publish): ",
        paste(hidden$inst_name, collapse = ", "), ". Check coverage by table")
    say("  in section 3. Suppression may also affect individual majors.")
  }
  missing <- filter(PUBLIC_INSTITUTIONS, !institution %in% tot_all$institution)
  say("  Public institutions in config with no bachelor's rows (", nrow(missing), "): ",
      paste(missing$inst_name, collapse = ", "))
  say("  (Coverage reflects this release and degree filter. ",
      "MUSC is not in the Census SC file.)")
  state_tot <- lvl(st, "state")
  for (h in HORIZONS) {
    share <- sum(tot[[paste0(h, "_grads_emp")]]) / sum(state_tot[[paste0(h, "_grads_emp")]])
    say("  Public universities = ", pc(share), " of all employed SC bachelor's graduates at ", toupper(h))
  }

  # -- Cohorts
  say(""); say("2. GRADUATION COHORTS AND WHICH HORIZONS EXIST (public, summed)")
  coh <- lvl(pub, "inst_cohort") %>% group_by(cohort) %>%
    summarise(across(paste0(HORIZONS, "_grads_emp"), ~ if (all(is.na(.x))) NA else sum(.x, na.rm = TRUE)))
  for (i in seq_len(nrow(coh))) {
    have <- toupper(HORIZONS[!is.na(unlist(coh[i, paste0(HORIZONS, "_grads_emp")]))])
    say("  ", coh$cohort[i], ": ", paste(have, collapse = ", "))
  }
  say("  Pooled ('All cohorts') numbers therefore mix different graduates at each horizon:")
  say("  Y1 pools 2001-2021 graduates, Y10 pools only 2001-2012. The 'same graduates'")
  say("  tables in 02 fix this by using only cohorts observed at every horizon compared.")

  # -- Suppression and coverage
  say(""); say("3. SUPPRESSION AND COVERAGE OF EACH TABLE USED (public institutions)")
  say("   coverage = employed graduates in the table / employed graduates in the institution totals")
  for (name in c("inst_cohort", "inst_industry", "inst_industry_cohort", "inst_division",
                 "inst_industry_division", "inst_cip", "inst_cip_industry")) {
    t <- lvl(pub, name)
    parts <- vapply(HORIZONS, function(h) {
      col <- paste0(h, "_grads_emp")
      sup <- mean(t[[paste0("status_", col)]] == "5")
      covered <- sum(t[[col]], na.rm = TRUE) / sum(tot[[col]])
      sprintf("%s %4s suppressed, %6s covered", toupper(h), pc(sup), pc(covered, 1))
    }, character(1))
    say(sprintf("  %-24s ", name), paste(parts, collapse = " | "))
  }

  # -- Logic checks
  say(""); say("4. LOGIC CHECKS")
  bad <- sum(vapply(HORIZONS, function(h)
    sum(df[[paste0(h, "_grads_emp_instate")]] > df[[paste0(h, "_grads_emp")]], na.rm = TRUE), numeric(1)))
  check(bad == 0, sprintf("In-state count never exceeds total employed (%d violations)", bad))
  dup <- sum(duplicated(df[, ID_COLS]))
  check(dup == 0, sprintf("No duplicate rows on identifier columns (%d duplicates)", dup))
  mism <- sum(vapply(HORIZONS, function(h)
    sum(df[[paste0("status_", h, "_grads_emp")]] != df[[paste0("status_", h, "_grads_emp_instate")]]), numeric(1)))
  check(mism == 0, sprintf(paste("'Employed' and 'employed in SC' are always suppressed together,",
                                 "check selection separately (%d mismatches)"), mism))

  for (pair in list(c("inst_industry", "industry"), c("inst_division", "geography"),
                    c("inst_cohort", "cohort"))) {
    t <- lvl(pub, pair[1])
    for (h in HORIZONS) for (m in c("grads_emp", "grads_emp_instate")) {
      col <- paste0(h, "_", m)
      s <- t %>% group_by(institution) %>%
        summarise(v = if (all(is.na(.data[[col]]))) NA else sum(.data[[col]], na.rm = TRUE)) %>%
        inner_join(select(tot, institution, base = all_of(col)), by = "institution")
      gap <- max(abs(s$v - s$base), na.rm = TRUE)
      check(gap <= 0.5, sprintf("%s: parts sum to institution totals for %s (max gap %s)", pair[1], col, fmt(gap)))
    }
  }
  d <- lvl(pub, "inst_division")
  for (h in HORIZONS) {
    outside <- sum(d[[paste0(h, "_grads_emp_instate")]][d$geography != "5"], na.rm = TRUE)
    check(outside == 0, paste0("In-state jobs appear only in the South Atlantic division at ", toupper(h)))
  }

  # -- Employment coverage
  say(""); say("5. WHO IS IN THE DENOMINATOR (public, all cohorts)")
  say("   TSI counts only graduates with a covered job somewhere in the US. 'No/marginal")
  say("   employment' covers graduate students, the self-employed, people working outside the")
  say("   US, people not working, and anyone else without a covered job.")
  for (h in HORIZONS) {
    e <- sum(tot[[paste0(h, "_grads_emp")]]); n <- sum(tot[[paste0(h, "_grads_nme")]])
    say(sprintf("  %s: %s employed, %s no/marginal employment -> %s of graduates are in the TSI denominator",
                toupper(h), fmt(e), fmt(n), pc(e / (e + n))))
  }
  low <- tot %>% mutate(cov = y1_grads_emp / (y1_grads_emp + y1_grads_nme)) %>% arrange(cov) %>% head(2)
  note <- if ("The Citadel" %in% low$inst_name)
    " (The Citadel's figure likely reflects graduates commissioning into the military.)" else ""
  say("  Lowest Y1 coverage: ", paste(sprintf("%s %s", low$inst_name, pc(low$cov)), collapse = ", "), note)

  say("")
  say(if (fails == 0) "ALL CHECKS PASSED" else sprintf("%d CHECK(S) FAILED -- investigate before using tables", fails))
  list(text = out, fails = fails)
}

# ---- 3. Main -----------------------------------------------------------------
dir.create(SAVED_DIR, showWarnings = FALSE)
flows_path <- FLOWS_CANDIDATES[file.exists(FLOWS_CANDIDATES)][1]
if (is.na(flows_path)) stop("Could not find pseof_sc.csv in raw_data. Download it from\n",
                            "https://lehd.ces.census.gov/data/pseo/latest_release/sc/pseof_sc.csv.gz")
message("Reading ", basename(flows_path), " (about a minute) ...")
raw <- read_filtered(flows_path)
prepared <- clean(raw$df)
write_csv(prepared, PREPARED_FILE, na = "")
message("Saved ", format(nrow(prepared), big.mark = ","), " rows to ", basename(PREPARED_FILE))

checks <- run_checks(prepared, raw$n_rows, flows_path)
writeLines(checks$text, CHECKS_FILE)
cat(checks$text, sep = "\n")
if (checks$fails > 0) stop("Data checks failed; see ", CHECKS_FILE)
