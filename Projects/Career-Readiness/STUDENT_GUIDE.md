[← Career readiness](README.md) · [R setup](../../Resources/R-Setup.md)

# Reproduce the school results

Open **Career-Readiness.Rproj** in RStudio. The commands below assume this folder is the working directory.

## Check a number first

Paste this into the R console. It uses the bundled school data and base R.

```r
schools <- read.csv("DataSnapshot/career_readiness_master.csv",
                    colClasses = c(school_id = "character", nces_school_id = "character"))
rates <- function(x) aggregate(x[c("overall_readiness", "cte_readiness")],
                               list(year = x$academic_year), mean, na.rm = TRUE)
rates(schools)
```

The first row should show about 58.6% overall readiness and 19.6% CTE readiness. Keeping IDs as text preserves leading zeros. Each year can have a different set of schools.

## Run the models

1. Follow [R setup](../../Resources/R-Setup.md) to install packages.
2. Open **Run.R** and click **Source**. It copies the bundled master into `data/processed/` if missing. An existing working master takes precedence.
3. Compare `outputs/regressions/fractional_logit/diagnostics.csv` with the [reference diagnostics](Results/diagnostics.csv). Expect 951 observations and 258 schools per full model, then 925 and 253 for the restricted sample.
4. In [effects.csv](Results/effects.csv), locate the rural versus city contrast for overall readiness. The estimate falls from about 4.35 to 2.96 percentage points after the restriction. Check whether each interval includes zero.

The [regression runner](scripts/regressions/run_regressions.R) calls scripts 09–11. For additional descriptive figures, source scripts 07 and 08 in [regressions](scripts/regressions/). Scripts 12 and 13 make poster graphics. The original PDF is preserved under Results.

## First extension

```r
years <- table(schools$school_id)
balanced <- schools[schools$school_id %in% names(years)[years == 4], ]
rates(balanced)
```

How much of the trend remains when you restrict the panel to schools observed in every year? Check missing outcomes and changes in school identifiers before interpreting the comparison.

## Rebuild from the original agencies

Use a fresh copy for this optional step. Run `source("scripts/building/build_master_dataset.R")` and then `source("Run.R")`. The build checks local files and attempts to download 12 state workbooks and seven NCES archives. The [state manifest](docs/scde-source-manifest.csv) and [NCES script](scripts/building/03_build_geography.R) identify the sources. Check years and file versions if an agency replaces a file.

The build was tested with the archived local inputs. The main analysis also ran independently from the included master on R 4.5.3 with [these packages](docs/packages.csv). All 132 response-scale estimates agreed with the earlier study to numerical precision. Small differences in standard errors and p-values changed no classifications at 5%. The optional figures and live downloads were outside that check.
