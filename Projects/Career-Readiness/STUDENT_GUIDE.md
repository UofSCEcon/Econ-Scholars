[← Career readiness](README.md) · [R setup](../../Resources/R-Setup.md)

# Career readiness research guide

Already have a copy? [Pull updates](../../Resources/GitHub-Guide.md#pull-updates) and [continue the study](#continue-the-study).

## Clone this project

Get **Career Readiness** and the shared guides. If you plan to submit changes and lack write access, [create a fork](../../Getting-Started.md#contributing-with-a-fork) first and use its URL in the first line.

Install [Git](https://git-scm.com/install/) if needed. Open **Terminal** on Mac or **Git Bash** on Windows in the folder where you keep your work. Run the first line, then the second once the first succeeds.

```sh
git clone -c merge.stat=false --filter=blob:none --sparse https://github.com/UofSCEcon/Econ-Scholars.git Econ-Career-Readiness
git -C Econ-Career-Readiness sparse-checkout set --cone Projects/Career-Readiness Resources
```

Open `Econ-Career-Readiness/Projects/Career-Readiness/Career-Readiness.Rproj` in [RStudio](../../Resources/R-Setup.md). The commands below assume this folder is the working directory.

## Continue the study

The team estimated school-level associations with year effects and clustered standard errors by school. Their [poster](Results/Poster.pdf) asks how much variation a district might explain. The new [districts.R starter](Extensions/districts.R) lets you explore the data before fitting a mixed-effects model.

1. Open **Extensions/districts.R** and click **Source**. This uses base R and the bundled school data. No rebuild is needed.
2. Check the console. In 2025–26, **264 schools** report overall readiness under **81 district labels**. The **45** groups with at least two reporting schools have an average range of **23.78 percentage points**. Each group contributes one range, from its lowest to its highest reported rate.
3. [Create a branch](../../Resources/GitHub-Guide.md#start-your-own-work) and save a copy under **Extensions**. Change `pathway` to `"cte_readiness"` and rerun. Inspect `districts` in RStudio. Which districts have the widest ranges? How many schools are in those districts?

This is a descriptive exercise. Larger groups have more chances to include an extreme value. A single school gives no comparison, so those ranges stay missing. Check district identifiers before combining years because names can change.

To build a model, start with [the existing specification](scripts/regressions/10_fractional_logit.R) and the [measurement notes](docs/METHODS.md). Keep the original scripts available for comparison. [Leave a note for the next team](../../Resources/GitHub-Guide.md#handoff-note) alongside your code.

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
3. Check the final console message. **Run.R** compares model sample sizes and school counts with the [reference diagnostics](Results/diagnostics.csv) and all 132 estimates with [effects.csv](Results/effects.csv) to within 0.001 percentage points. Expect 951 observations and 258 schools per full model, then 925 and 253 for the restricted sample. If results differ, check [working inputs after a pull](../../Resources/GitHub-Guide.md#what-stays-on-your-computer) and inspect `outputs/regressions/fractional_logit/`.
4. In [effects.csv](Results/effects.csv), locate the rural versus city contrast for overall readiness. The estimate falls from about 4.35 to 2.96 percentage points after the restriction. Check whether each interval includes zero.

The [regression runner](scripts/regressions/run_regressions.R) calls scripts 09–11. For additional descriptive figures, source scripts 07 and 08 in [regressions](scripts/regressions/). Scripts 12 and 13 make poster graphics. The original PDF is preserved under Results.

## Practice exercise

Reproduce the team’s comparison from *Career Readiness Preliminary Findings*. Start with the `schools` data from the first exercise. Of the 247 schools observed in all four years, how many reported overall readiness in both the first and last years?

```r
years <- table(schools$school_id)
balanced <- schools[schools$school_id %in% names(years)[years == 4], ]
first <- subset(balanced, academic_year == "2022-23", c(school_id, overall_readiness))
last <- subset(balanced, academic_year == "2025-26", c(school_id, overall_readiness))
paired <- merge(first, last, by = "school_id", suffixes = c("_first", "_last"))
change <- with(paired, overall_readiness_last - overall_readiness_first)
sum(!is.na(change))
round(100 * mean(change > 0, na.rm = TRUE), 1)
```

You should find **243 schools** with both rates. Of those, **93.8%** reported an increase. How would you calculate the average change in percentage points across all 243 schools? Compare your answer with step 7 of [the team’s descriptive analysis](scripts/regressions/07_descriptive_trends.R).

## Future research

See [the team’s proposed extensions](README.md#possible-extensions) for questions about districts, local employers and changes in readiness policy. To start, check which measures are already in the school data and which would require another source.

## Rebuild from the original agencies

Use a fresh copy for this optional step. Run `source("scripts/building/build_master_dataset.R")` and then `source("Run.R")`. The build checks local files and attempts to download 12 state workbooks and seven NCES archives. The [state manifest](docs/scde-source-manifest.csv) and [NCES script](scripts/building/03_build_geography.R) identify the sources. Check years and file versions if an agency replaces a file.

The build was tested with the archived local inputs. The main analysis also ran independently from the included master on R 4.5.3 with [these packages](docs/packages.csv). All 132 response-scale estimates agreed with the earlier study to numerical precision. Small differences in standard errors and p-values changed no classifications at 5%. The optional figures and live downloads were outside that check.
