[← Talent Stickiness](README.md) · [R setup](../../Resources/R-Setup.md)

# Talent Stickiness research guide

Already have a copy? [Pull updates](../../Resources/GitHub-Guide.md#pull-updates) and [continue the study](#continue-the-study).

## Clone this project

Get **Talent Stickiness** and the shared guides. If you plan to submit changes and lack write access, [create a fork](../../Getting-Started.md#contributing-with-a-fork) first and use its URL in the first line.

Install [Git](https://git-scm.com/install/) if needed. Open **Terminal** on Mac or **Git Bash** on Windows in the folder where you keep your work. Run the first line, then the second once the first succeeds.

```sh
git clone -c merge.stat=false --filter=blob:none --sparse https://github.com/UofSCEcon/Econ-Scholars.git Econ-Talent-Stickiness
git -C Econ-Talent-Stickiness sparse-checkout set --cone Projects/Talent-Stickiness Resources
```

Open `Econ-Talent-Stickiness/Projects/Talent-Stickiness/Talent-Stickiness.Rproj` in [RStudio](../../Resources/R-Setup.md). Use the [reference workbook](Results/Tables.xlsx) to check the figures as you go.

## Continue the study

Stergos Trintis suggested [breaking down retention by major](README.md#possible-extensions). His workbook already includes statewide public university rates by field in **T10 Majors** and university-level figures in **E03 Major cells**. The new [majors.R starter](Extensions/majors.R) compares each university with the pooled rate for the same field five years after graduation.

1. Run `install.packages("openxlsx")` in the R console if needed. Open **Extensions/majors.R** and click **Source**. The example uses the saved workbook directly.
2. Check the console. For business (code `"52"`), **12 universities** appear and the combined in-state employment share is **48.5%**. The benchmark includes each university and weights by covered employment. The `gap_pp` column reports each school’s difference from the benchmark in percentage points, calculated before rounding.
3. [Create a branch](../../Resources/GitHub-Guide.md#start-your-own-work) and save a copy under **Extensions**. Change `major` to `"09"` for communication and journalism. Keep both digits. Which universities still appear, and how did the benchmark change?

The starter excludes school and major combinations with missing rates or fewer than 50 employed graduates. An absent row does not mean zero graduates stayed. Differences in job location can reflect who enrolled and where jobs were available.

To trace the calculations, see `t10_majors()` in [the tables script](code/02_build_tables.R) and `e03_cells()` in [the earnings script](code/04_earnings.R). To use your rebuilt workbook, change `workbook` in your copy to `"saved_data/sc_tsi_tables.xlsx"`. [Leave a note for the next team](../../Resources/GitHub-Guide.md#handoff-note) alongside your code.

## Check a number first

In **T01 Headline**, find the SC public universities row for 2001–12. The following code reads that row with the project's Excel package. Install packages using [R setup](../../Resources/R-Setup.md) before running it.

```r
headline <- openxlsx::read.xlsx("Results/Tables.xlsx", sheet = "T01 Headline")
round(100 * headline[2, 3:5], 1)
```

Expect **65.5%, 56.4% and 52.9%**. Each percentage divides graduates working in South Carolina by graduates with covered U.S. employment at that horizon.

## Build the workbook

1. Close the workbook in Excel. Open **Run.R** and click **Source**. A first run extracts the public tables into `raw_data/`. If that directory exists, the script uses its files. Start from a fresh copy to restore the study inputs.
2. Look in `saved_data/` for the 01, 04 and 05 check logs. All three should end with `ALL CHECKS PASSED`. Check that step 01 read 1,831,620 rows and retained 9,277.
3. Check the final console message. **Run.R** compares all six public university employment counts and shares in T01 with the reference workbook. Counts must match exactly and shares must agree within 0.001 percentage points. If they differ, check [working inputs after a pull](../../Resources/GitHub-Guide.md#what-stays-on-your-computer).
4. Compare the earnings and enrollment results in `saved_data/sc_tsi_tables.xlsx` with the reference workbook separately. See the [code guide](code/README.md) for each step. For a separate print build, see [poster instructions](poster/README.md).

## Practice exercise

Compare the two rows of **T01 Headline** to see how the choice of graduating classes affects the reported employment shares.

```r
round(100 * (headline[2, 3:5] - headline[1, 3:5]), 1)
```

Explain why the one-year gap is about 3.9 percentage points while the ten-year gap is zero. The pooled row includes classes through 2021 for year one, 2018 for year five and 2012 for year ten. The second row uses 2001–12 throughout. Repeat the comparison for an institution in T02.

## Future research

**Stergos Trintis** proposed [four research extensions in his presentation notes](README.md#possible-extensions), covering neighboring states, college majors, migration into South Carolina and additional credentials.

## Data and verification

[Public tables](DataSnapshot/public-tables.zip) contains the U.S. Census Bureau’s South Carolina Post-Secondary Employment Outcomes flows and earnings tables (R2025Q4) and 12 NCES IPEDS Fall Enrollment part C residence tables for even years from 1996 through 2018. The [source inventory](docs/sources.csv) also records two reference files used to transcribe the institution list and state industry projections. The values and crosswalks are in [config.R](code/config.R).

All five steps ran on R 4.5.3 with [these package versions](docs/packages.csv). All three check logs passed. The archived poster represents the original study. Rebuilt commentary clarifies limitations of earnings weights and suppression. The poster layout was outside the analysis check.
