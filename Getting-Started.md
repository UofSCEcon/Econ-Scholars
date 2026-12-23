[← Econ Scholars](README.md)

# Continue an Econ Scholars project

New to GitHub? **Clone** once to get a folder linked to GitHub. **Pull** to bring new work into that folder. If you already have a clone, [update it here](Resources/GitHub-Guide.md#pull-updates).

## Clone the repository

1. Install [GitHub Desktop](https://desktop.github.com/) and sign in. Open [UofSCEcon/Econ-Scholars](https://github.com/UofSCEcon/Econ-Scholars). You can clone this public repository without joining the organization.
2. If you plan to contribute and lack write access, select **Fork → Create fork** on GitHub first. Open your fork. It gives you a place to publish a branch for review.
3. Choose **Code → Open with GitHub Desktop**, choose a local folder and click **Clone**. Keep both studies in the same folder structure.
4. Install [R and RStudio](Resources/R-Setup.md). In the cloned folder, open **Projects**, choose a study and double-click its **.Rproj** file.

Prefer a terminal? Run this once for a public copy. If you created a fork, use its HTTPS address instead.

```sh
git clone https://github.com/UofSCEcon/Econ-Scholars.git
cd Econ-Scholars
```

A [ZIP download](https://github.com/UofSCEcon/Econ-Scholars/archive/refs/heads/main.zip) is useful for a one-time look. A ZIP cannot pull updates. If you started in a ZIP, clone into a separate folder, create a branch and copy over only your new work.

## Run a small example

In RStudio, open the starter under **Extensions** and click **Source**. Each starter reads a saved project file and prints a comparison. Neither starter needs the full study to run first.

| Open in RStudio | Starter | What to look for |
| --- | --- | --- |
| [Career-Readiness.Rproj](Projects/Career-Readiness/) | [districts.R](Projects/Career-Readiness/STUDENT_GUIDE.md#continue-the-study) · base R | 45 district groups have at least two reported rates in 2025–26. |
| [Talent-Stickiness.Rproj](Projects/Talent-Stickiness/) | [majors.R](Projects/Talent-Stickiness/STUDENT_GUIDE.md#continue-the-study) · install `openxlsx` | 48.5% of business graduates with covered jobs worked in South Carolina after five years. |

## Reproduce the previous team’s work

Follow [R setup](Resources/R-Setup.md) inside the chosen project. Open **Run.R** and click **Source**. Watch the end of the console output for **Baseline check passed** or **Baseline differs**. The check compares selected results with the previous team’s saved files. The study guides explain exactly what it checks.

## Build on it

1. [Create a branch](Resources/GitHub-Guide.md#start-your-own-work) for your question. Use **Save As** to give your copy of the starter a descriptive name inside **Extensions**.
2. Change one setting and rerun your file. Check how the sample and the result change. Keep the reference files under **Results** and **DataSnapshot** intact.
3. [Share the code and leave a handoff](Resources/GitHub-Guide.md#share-your-work) so the next student can reproduce your last result and find the next question.

## Bring something to your next meeting

Choose one result you can explain in plain English. Record the script, the table or figure, the population it covers, and one reason the estimate might change. Then suggest one comparison that would test your explanation.

For help sharing a change, see [GitHub for students](Resources/GitHub-Guide.md). For a new study, copy the [project template](Resources/Project-Template/README.md).
