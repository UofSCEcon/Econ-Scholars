[← Econ Scholars](../../README.md) &nbsp; / &nbsp; Education

# Career readiness in South Carolina high schools

**Marie Parungao, Jayden Gillette, Matthew Barber and Ryan Young**

**[Clone this project](STUDENT_GUIDE.md#clone-this-project)** · [Read the poster](Results/Poster.pdf) · [Continue the study](STUDENT_GUIDE.md#continue-the-study) · [Run the analysis](STUDENT_GUIDE.md#run-the-models) · [Methods and results](docs/METHODS.md) · [School data](DataSnapshot/career_readiness_master.csv)

South Carolina students can qualify through career and technical education (CTE), assessments, work-based learning, military aptitude testing (ASVAB) or an employability credential. Which pathways grew, and how did they vary across schools?

<img src="docs/images/figure.png" width="680" alt="Average overall readiness grew from 58.6% to 74.5%. CTE rose from 19.6% to 34.0% across four school years.">

*Each school with a reported value has equal weight within its year. The chart shows overall readiness and four pathways. Employability credentials averaged less than 1% each year. Students can qualify through multiple pathways.*

## What the team found

Across **277 schools and 1,047 school-year records**, the average overall readiness rate rose by about 16 percentage points. CTE grew by about 14 points. In the adjusted models, rural schools had higher CTE, work-based learning and ASVAB readiness rates than city schools. These school-level associations cannot establish what caused an individual student to qualify.

The [model sample](Results/diagnostics.csv) includes 951 records from 258 schools after excluding missing values. The [fractional-logit estimates](Results/effects.csv) report differences in percentage points. Compare the full sample with the sample restricted to graduation cohorts of at least 30 students.

## How the data fit together

The team matched South Carolina Department of Education report cards and enrollment counts to federal school directories and geographic classifications. The [workbook manifest](docs/scde-source-manifest.csv) lists the state sources. The [source inventory](docs/sources.csv) includes file checksums for the state and federal inputs.

Before extending the study, check the one-year gap between the attendance measures and the readiness year. Most 2025–26 locale classifications also carry forward from 2024–25. See the [measurement notes](docs/METHODS.md) and [matched-school exercise](STUDENT_GUIDE.md#practice-exercise).

## Possible extensions

In the “Future Research” section of their [poster](Results/Poster.pdf), **Marie Parungao, Jayden Gillette, Matthew Barber and Ryan Young** highlighted two directions for future students.

1. How much do readiness rates vary **between districts and within each district**? The poster describes using a mixed-effects model that groups schools by district.
2. Could **local industries and employer partnerships** help explain geographic differences in how students qualify?

The team’s *Revised Career Readiness Proposal* also suggested testing whether the share of eighth graders who complete an Individual Graduation Plan in each district predicts later readiness rates.

The proposal’s post-presentation recommendations called for tracking policy changes. The team raised a related question in *Career Readiness Preliminary Findings*. Did the state measure readiness consistently across all four years?
