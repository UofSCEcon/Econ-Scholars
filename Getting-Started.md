[← Econ Scholars](README.md)

# Continue an Econ Scholars project

**Clone** once to get a folder linked to GitHub. **Pull** to bring new work into that folder. If you already have a clone, [update it here](Resources/GitHub-Guide.md#pull-updates).

## Clone the repository

Choose **one project** below. Copy the two commands in its guide into your terminal. Each set creates a new folder with one study’s code, data and results, plus the shared guides. You can do this without a GitHub account.

| Project | What you’ll study | Folder on your computer |
| --- | --- | --- |
| [Clone Career Readiness](Projects/Career-Readiness/STUDENT_GUIDE.md#clone-this-project) | How South Carolina high schools prepare students for work | `Econ-Career-Readiness` |
| [Clone Talent Stickiness](Projects/Talent-Stickiness/STUDENT_GUIDE.md#clone-this-project) | Where South Carolina’s university graduates work | `Econ-Talent-Stickiness` |

Install [R and RStudio](Resources/R-Setup.md). In your new folder, open **Projects**, then the study folder, and double-click its **.Rproj** file. If you’re browsing locally, [both posters and study guides are on GitHub](https://github.com/UofSCEcon/Econ-Scholars#student-research).

### Contributing with a fork

If you plan to submit changes and lack write access, sign in to GitHub and choose **Fork → Create fork** on [Econ-Scholars](https://github.com/UofSCEcon/Econ-Scholars) first. This gives you an online copy where you can publish your work. On your fork, select **Code → HTTPS** and copy the URL. Replace just the URL in your study’s first command. Run both lines.

<details>
<summary>Get both projects with GitHub Desktop</summary>

Install [GitHub Desktop](https://desktop.github.com/) and sign in. Open [Econ-Scholars](https://github.com/UofSCEcon/Econ-Scholars) or your fork. Choose **Code → Open with GitHub Desktop**, pick a local folder and click **Clone**. This downloads both studies. Open one **.Rproj** at a time.

A [ZIP download](https://github.com/UofSCEcon/Econ-Scholars/archive/refs/heads/main.zip) also includes both studies. A ZIP cannot pull updates. If you started in a ZIP, clone into a separate folder, create a branch and copy over only your new work.

</details>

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
