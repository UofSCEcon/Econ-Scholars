# =============================================================================
# config.R -- every setting and label for the SC Talent Stickiness project.
#
# The other scripts source this file, so if a scoping decision changes (another
# sector, another degree level), change it here once and re-run run_all.R.
#
# Project scope (agreed with SC DEW):
#   * Institutions: all South Carolina PUBLIC institutions
#   * Degrees:      bachelor's only (PSEO degree_level "05")
#   * Focal sectors (NAICS 2-digit, industry of the graduate's job):
#       51 Information
#       52 Finance and Insurance
#       54 Professional, Scientific, and Technical Services
#       55 Management of Companies and Enterprises
# =============================================================================

# ---- 0. Packages (installed automatically the first time) -------------------
PACKAGES <- c("dplyr", "tidyr", "readr", "ggplot2", "openxlsx", "scales")
# A package counts as missing if it (or anything it depends on, e.g. openxlsx -> zip) won't load.
not_loadable <- function(pkgs) pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
missing_pkgs <- not_loadable(PACKAGES)
if (length(missing_pkgs)) {
  lib <- .libPaths()[1]
  if (file.access(lib, 2) != 0) {          # main library not writable -> use a personal one
    lib <- Sys.getenv("R_LIBS_USER")
    dir.create(lib, recursive = TRUE, showWarnings = FALSE)
    .libPaths(c(lib, .libPaths()))
  }
  message("Installing (one time): ", paste(missing_pkgs, collapse = ", "))
  install.packages(missing_pkgs, lib = lib, dependencies = TRUE, repos = "https://cloud.r-project.org")
  still_missing <- not_loadable(PACKAGES)
  if (length(still_missing)) {
    stop("These packages could not be installed: ", paste(still_missing, collapse = ", "),
         "\nRun this in the Console and check its messages:\n  install.packages(c(\"",
         paste(still_missing, collapse = "\", \""), "\"), dependencies = TRUE)", call. = FALSE)
  }
}
suppressPackageStartupMessages(invisible(lapply(PACKAGES, library, character.only = TRUE)))
options(dplyr.summarise.inform = FALSE, readr.show_progress = FALSE)

# ---- 1. Folders --------------------------------------------------------------
# The scripts look for the folder that contains "raw_data", so the `code` folder
# can sit inside the data folder (data/code) or next to it (project/code).
if (!exists("CODE_DIR")) CODE_DIR <- getwd()

find_data_dir <- function(code_dir) {
  candidates <- c(dirname(code_dir), file.path(dirname(code_dir), "data"), code_dir,
                  getwd(), dirname(getwd()), file.path(getwd(), "data"))
  for (d in candidates) if (dir.exists(file.path(d, "raw_data"))) return(normalizePath(d))
  stop("Could not find a 'raw_data' folder. Expected layout: <project>/data/raw_data/pseof_sc.csv\n",
       "Tip: in RStudio, use Session > Set Working Directory > To Source File Location.")
}

DATA_DIR  <- find_data_dir(CODE_DIR)
RAW_DIR   <- file.path(DATA_DIR, "raw_data")
SAVED_DIR <- file.path(DATA_DIR, "saved_data")
CHART_DIR <- file.path(SAVED_DIR, "charts")

FLOWS_CANDIDATES  <- file.path(RAW_DIR, c("pseof_sc.csv", "pseof_sc.csv.gz"))
# Reference files in raw_data that the code does not read: pseo_sc_institutions.csv (the
# source of the institution list in section 2) and SC_Industry-Public-Projections-2024-2034.pdf
# (the source of the DEW numbers typed into section 5).

PREPARED_FILE <- file.path(SAVED_DIR, "pseof_sc_bachelors_prepared.csv")
CHECKS_FILE   <- file.path(SAVED_DIR, "01_data_checks.txt")
TABLES_FILE   <- file.path(SAVED_DIR, "sc_tsi_tables.xlsx")

# ---- 2. Scope ----------------------------------------------------------------
DEGREE        <- "05"                    # 05 = Baccalaureate
HORIZONS      <- c("y1", "y5", "y10")    # years after graduation
FOCAL_SECTORS <- c("51", "52", "54", "55")
MIN_N         <- 50                      # fewer employed graduates than this -> "small cell"

# Public institutions in the Census SC institution list (pseo_sc_institutions.csv).
# Only the 12 four-year publics report bachelor's degrees in PSEO; the USC Palmetto
# College 2-year campuses and the 16 technical colleges are listed so the scope is
# "all public institutions", but only four-year schools have usable totals. MUSC is not in the file.
PUBLIC_INSTITUTIONS <- tibble::tribble(
  ~institution, ~inst_name,                       ~inst_group,
  "00344800",   "USC Columbia",                   "Research university",
  "00342500",   "Clemson",                        "Research university",
  "00342800",   "College of Charleston",          "Comprehensive university",
  "00345100",   "Coastal Carolina",               "Comprehensive university",
  "00695100",   "USC Upstate",                    "Comprehensive university",
  "00345600",   "Winthrop",                       "Comprehensive university",
  "00922600",   "Francis Marion",                 "Comprehensive university",
  "00344900",   "USC Aiken",                      "Comprehensive university",
  "00343500",   "Lander",                         "Comprehensive university",
  "00344600",   "SC State",                       "Comprehensive university",
  "00342300",   "The Citadel",                    "Comprehensive university",
  "00345000",   "USC Beaufort",                   "Comprehensive university",
  # Public, but no usable bachelor's totals in this extract
  "00342600",   "USC Sumter",                     "USC 2-year campus",
  "00345300",   "USC Lancaster",                  "USC 2-year campus",
  "00345400",   "USC Salkehatchie",               "USC 2-year campus",
  "00492700",   "USC Union",                      "USC 2-year campus",
  "00399000",   "Florence-Darlington Tech",       "Technical college",
  "00399100",   "Greenville Tech",                "Technical college",
  "00399200",   "Piedmont Tech",                  "Technical college",
  "00399300",   "Midlands Tech",                  "Technical college",
  "00399400",   "Spartanburg CC",                 "Technical college",
  "00399500",   "Central Carolina Tech",          "Technical college",
  "00399600",   "York Tech",                      "Technical college",
  "00492000",   "Trident Tech",                   "Technical college",
  "00492500",   "Horry-Georgetown Tech",          "Technical college",
  "00492600",   "Tri-County Tech",                "Technical college",
  "00536300",   "Denmark Tech",                   "Technical college",
  "00681500",   "Orangeburg-Calhoun Tech",        "Technical college",
  "00760200",   "Northeastern Tech",              "Technical college",
  "00932200",   "Williamsburg Tech",              "Technical college",
  "00991000",   "Tech College of the Lowcountry", "Technical college",
  "01005600",   "Aiken Tech",                     "Technical college"
)

# ---- 3. Which Census tables we use -------------------------------------------
# The PSEO flows file is ~40 pre-built tables stacked together; agg_level_pseo says
# which table a row belongs to. Public-only numbers must be built from the
# INSTITUTION-level tables (the statewide tables also include private colleges).
# For SC's public bachelor's cells check suppression and the coverage of each
# breakdown against published totals in 01_prepare_data.R.
AGG <- c(
  state                  = 26,   # statewide, all institutions incl. private (context only)
  state_cohort           = 32,
  state_industry         = 74,
  state_division         = 122,
  inst                   = 38,   # institution
  inst_cip               = 40,   # institution x 2-digit major
  inst_cohort            = 44,   # institution x graduation cohort
  inst_industry          = 86,   # institution x NAICS sector of the job
  inst_cip_industry      = 88,   # institution x major x NAICS sector
  inst_industry_cohort   = 92,
  inst_division          = 134,  # institution x Census division of the job
  inst_industry_division = 182
)

# ---- 4. Labels ---------------------------------------------------------------
NAICS <- c(
  "11" = "Agriculture", "21" = "Mining", "22" = "Utilities", "23" = "Construction",
  "31-33" = "Manufacturing", "42" = "Wholesale Trade", "44-45" = "Retail Trade",
  "48-49" = "Transportation & Warehousing", "51" = "Information",
  "52" = "Finance & Insurance", "53" = "Real Estate", "54" = "Professional & Technical Services",
  "55" = "Management of Companies", "56" = "Administrative & Waste Services",
  "61" = "Educational Services", "62" = "Health Care & Social Assistance",
  "71" = "Arts & Entertainment", "72" = "Accommodation & Food Services",
  "81" = "Other Services", "92" = "Public Administration"
)

DIVISIONS <- c(
  "1" = "New England", "2" = "Middle Atlantic", "3" = "East North Central",
  "4" = "West North Central", "5" = "South Atlantic", "6" = "East South Central",
  "7" = "West South Central", "8" = "Mountain", "9" = "Pacific", "Z" = "Unclassified"
)
# South Atlantic = DE, DC, FL, GA, MD, NC, SC, VA, WV. The public data reports
# out-of-state jobs only by division, so "Rest of South Atlantic" (incl. Charlotte
# and Atlanta) is the finest split available.

CIP2 <- c(
  "01" = "Agriculture", "03" = "Natural Resources", "04" = "Architecture",
  "05" = "Area & Ethnic Studies", "09" = "Communication & Journalism",
  "10" = "Communications Technology", "11" = "Computer & Information Sciences",
  "12" = "Personal & Culinary Services", "13" = "Education", "14" = "Engineering",
  "15" = "Engineering Technologies", "16" = "Foreign Languages", "19" = "Family & Consumer Sciences",
  "22" = "Legal Studies", "23" = "English", "24" = "Liberal Arts & General Studies",
  "25" = "Library Science", "26" = "Biological Sciences", "27" = "Mathematics & Statistics",
  "28" = "Military Science", "29" = "Military Technologies", "30" = "Interdisciplinary Studies",
  "31" = "Parks, Recreation & Kinesiology", "38" = "Philosophy & Religion",
  "39" = "Theology", "40" = "Physical Sciences", "41" = "Science Technologies",
  "42" = "Psychology", "43" = "Criminal Justice & Homeland Security",
  "44" = "Public Administration & Social Work", "45" = "Social Sciences (incl. Economics)",
  "46" = "Construction Trades", "47" = "Mechanic & Repair", "48" = "Precision Production",
  "49" = "Transportation", "50" = "Visual & Performing Arts", "51" = "Health Professions",
  "52" = "Business, Management & Marketing", "54" = "History"
)

# ---- 5. SC DEW industry projections, 2024-2034 -------------------------------
# Transcribed from DEW's "S.C. Industry Employment Projections, 2024-2034"
# (raw_data/SC_Industry-Public-Projections-2024-2034.pdf), 2-digit NAICS sector rows.
# DEW publishes no Public Administration (92) row, so that sector has no projection.
# NOTE: several DEW lines, including Professional, Scientific & Technical Services
# (540000), show an identical +12.34% (1.17%/yr). That repeated value looks like a
# default or capped model rate rather than a sector-specific forecast; confirm with DEW.
DEW_PROJECTIONS <- tibble::tribble(
  ~industry, ~dew_base_2024, ~dew_proj_2034,
  "11",        13124,   12703,
  "21",         2263,    2396,
  "22",        11158,   11557,
  "23",       117968,  124600,
  "31-33",    263789,  287079,
  "42",        83580,   91038,
  "44-45",    267980,  291282,
  "48-49",     81765,   89077,
  "51",        28275,   31059,
  "52",        82828,   86386,
  "53",        35399,   39481,
  "54",       133921,  150447,
  "55",        23567,   25106,
  "56",       154651,  162282,
  "61",       180795,  188094,
  "62",       297218,  336159,
  "71",        37345,   42177,
  "72",       245044,  268759,
  "81",       114169,  123743
)
DEW_TOTAL <- c(base = 2466055, proj = 2668888)   # Total All Industries (incl. self-employed)

# ---- 6. Arizona benchmark (PSEO Coalition / ASU report, Executive Summary) ---
# Bachelor's graduates of ASU, NAU and UA, cohorts pooled. Approximate ("roughly 70%").
ARIZONA_TSI <- c(y1 = 0.70, y5 = 0.61, y10 = 0.58)

# ---- 7. Earnings extension (04_earnings.R) -----------------------------------
# PSEO earnings file. Earnings are published ONLY by state, institution, major (CIP)
# and cohort: Census publishes no earnings by industry or by job location, so earnings
# cannot be split by sector or into SC stayers vs leavers.
EARN_CANDIDATES  <- file.path(RAW_DIR, c("pseoe_sc.csv", "pseoe_sc.csv.gz"))
EARN_CHECKS_FILE <- file.path(SAVED_DIR, "04_earnings_checks.txt")
EARN_AGG <- c(state = 26, inst = 38, inst_cip = 40, inst_cohort = 44)
DOLLAR_YEAR <- 2023   # release R2025Q4: earnings adjusted to 2023 dollars with CPI-U (Census PSEO data notices)

# ---- 8. Out-of-state enrollment extension (05_out_of_state.R) ----------------
# IPEDS Fall Enrollment "Residence of first-time students" files (EF<year>C), even years
# 1996-2018 (residence reporting is required only in even years). Saved in raw_data/ipeds/.
IPEDS_DIR       <- file.path(RAW_DIR, "ipeds")
OOS_CHECKS_FILE <- file.path(SAVED_DIR, "05_out_of_state_checks.txt")
# IPEDS UNITID -> PSEO institution code (the PSEO code is the 8-digit OPE ID).
# Verified against the College Scorecard API (school.state = SC, public), Nov 2026.
IPEDS_UNITID <- c(
  "00344800" = "218663",   # USC Columbia
  "00342500" = "217882",   # Clemson
  "00342800" = "217819",   # College of Charleston
  "00345100" = "218724",   # Coastal Carolina
  "00695100" = "218742",   # USC Upstate
  "00345600" = "218964",   # Winthrop
  "00922600" = "218061",   # Francis Marion
  "00344900" = "218645",   # USC Aiken
  "00343500" = "218229",   # Lander
  "00344600" = "218733",   # SC State
  "00342300" = "217864",   # The Citadel
  "00345000" = "218654"    # USC Beaufort
)
OOS_BASE_LAG <- 4            # graduation year minus entering year in the main specification
OOS_LAGS     <- 3:6          # lags tested
N_BOOT       <- 9999         # wild cluster bootstrap draws
