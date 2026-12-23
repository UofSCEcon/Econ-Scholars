[← Talent Stickiness](README.md) · [R setup](../../Resources/R-Setup.md)

# Reproduce graduate employment shares

Open **Talent-Stickiness.Rproj** in RStudio. Use the [reference workbook](Results/Tables.xlsx) to check the figures as you go.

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
3. Compare `saved_data/sc_tsi_tables.xlsx` with the reference workbook. Start with T01, then compare the earnings and enrollment results. See the [code guide](code/README.md) for each step. For a separate print build, see [poster instructions](poster/README.md).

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
