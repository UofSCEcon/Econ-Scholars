[← Talent Stickiness](../README.md) · [Setup and first run](../STUDENT_GUIDE.md)

# Analysis scripts

Run [Run.R](../Run.R) from the project folder to extract the bundled tables and run all five steps. For later runs with local inputs in place, use `source("code/run_all.R")`. The configuration can install missing packages.

## Data sources

| File | Source |
|---|---|
| `pseof_sc.csv`, `pseoe_sc.csv` | U.S. Census Bureau, Post-Secondary Employment Outcomes (PSEO), South Carolina flows and earnings files, release R2025Q4 |
| `ipeds/ef*.csv` | NCES IPEDS Fall Enrollment, residence of first-time freshmen (part C), even years 1996-2018 |
| `SC_Industry-Public-Projections-2024-2034.pdf` | SC Department of Employment and Workforce, S.C. Industry Employment Projections 2024-2034 |
| Arizona benchmark (in `config.R`) | Arizona PSEO Coalition / Arizona State University Talent Stickiness report |

## What each file does

| File | Job |
|---|---|
| `config.R` | Every setting: packages, scope, institution list, sector labels, DEW projections, Arizona benchmark |
| `01_prepare_data.R` | Filters the 1.8M-row Census file to the ~9K rows needed; blanks suppressed values; writes data checks |
| `02_build_tables.R` | Builds all tables into one Excel workbook (its README tab explains each one) |
| `03_make_charts.R` | Slide-ready 16:9 PNG charts with ggplot2 |
| `04_earnings.R` | Adds PSEO earnings: checks file, "E" sheets appended to the workbook, charts 09-10. Never changes the T sheets or charts 01-08 |
| `05_out_of_state.R` | Out-of-state enrollment (IPEDS) vs TSI: two-way fixed-effects panel, "O" sheets, charts 11-13 |
| `run_all.R` | Runs the five steps in order |

## Coverage and earnings

Review the three check logs in saved_data for suppressed cells and variation in the graduation cohorts available at each horizon. A missing cell can affect the published ratio even when Census suppresses numerator and denominator together.

Census reports earnings in 2023 dollars by school, major and cohort. The weighted index gives graduates in each school and major the same median earnings weight regardless of where they work. The E00 notes explain this proxy.

## Out-of-state enrollment (step 5)

Matches each PSEO cohort to the entering freshman classes that produced it (main lag:
4 years) and regresses school x cohort TSI on the out-of-state share of those freshmen,
with school and cohort fixed effects. With only 12 schools, inference uses a wild cluster
bootstrap. Because the regression may also pick up other changes at a school, USC's
counterfactual is also shown with stay-rate gaps calibrated to other states' reports.
The UNITID-to-PSEO crosswalk is in `config.R` (section 8). `O00 Out-of-state notes` defines
every O table. Results are associations, not proof of cause.

## Changing the scope

The study uses public institutions, bachelor's degrees and four focal industries. Before changing config.R, review the filters, chart labels, crosswalks, Arizona benchmark and validation checks. The poster assumes the original scope. Rerun the full pipeline after changing an input.
