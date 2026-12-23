[← Getting started](../Getting-Started.md)

# Set up R

Install [R](https://cran.r-project.org/) for your operating system, then [RStudio Desktop](https://posit.co/download/rstudio-desktop/). R runs the code. RStudio puts the code, console, files and plots in one window.

Open the **.Rproj** file inside the study you chose. For the full analysis, paste these lines in the Console pane and press Enter. Repeat inside the other study if you plan to run both. The short [starter examples](../Getting-Started.md#run-a-small-example) use fewer packages.

```r
packages <- read.csv("docs/packages.csv")$package
needed <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(needed)) install.packages(needed, repos = "https://cloud.r-project.org")
```

Each study lists the versions used for its reference run. This command installs available releases for missing packages. The optional print poster uses extra packages listed in its own guide.

Open **Run.R** and click **Source**. If you prefer a terminal, run `Rscript --vanilla Run.R` inside the study folder.

## If something goes wrong

- **Cannot find a file** — Run `getwd()` and `list.files()`. You should see Run.R and DataSnapshot. If you see Projects and Resources, open the study’s .Rproj file one level below Projects.
- **Package error** — Restart RStudio, repeat the setup above and read the first error. With older dplyr releases, update dplyr to support the relationship argument used by Career Readiness.
- **Different results** — Check your working inputs against a fresh download. Save `sessionInfo()` and the first point where your sample size or estimate differs.

[Career Readiness](../Projects/Career-Readiness/STUDENT_GUIDE.md) · [Talent Stickiness](../Projects/Talent-Stickiness/STUDENT_GUIDE.md)
