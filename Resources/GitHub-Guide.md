[← Getting started](../Getting-Started.md)

# GitHub for returning students

Start with the [one-time clone instructions](../Getting-Started.md#clone-the-repository). A clone keeps the files, their history and a connection to GitHub. The shared version lives on the **main** branch of [UofSCEcon/Econ-Scholars](https://github.com/UofSCEcon/Econ-Scholars).

## Pull updates

1. Save your files. Commit any work you want to keep on your own branch before switching. In GitHub Desktop, select **Econ-Scholars** and switch **Current Branch** to **main**.
2. **If you cloned a fork**, open your fork’s main branch on GitHub first. Select **Sync fork → Update branch** if updates are available. This brings the organization’s changes into your online copy.
3. In Desktop, click **Fetch origin** to check for changes and **Pull origin** if it appears. Check **History** for the newest commit. If Git reports a conflict, keep both versions and ask a teammate to review it with you.
4. If you have a work branch, switch back to it. To bring the new changes into it, use **Current Branch → Choose a branch to merge**, select **main** and review the merge. Otherwise, [start a branch](#start-your-own-work) when you are ready. Restart R before rerunning changed code.

<details>
<summary>Equivalent terminal commands</summary>

From the repository folder, check that your work is committed. If you use a fork, sync its main branch on GitHub as described above.

```sh
git status
git switch main
git pull --ff-only origin main
```

To continue an **existing** branch, substitute your branch name below.

```sh
git switch compare-school-samples
git merge main
```

To **start** a branch instead, run `git switch -c compare-school-samples` from the updated main branch.

</details>

### What stays on your computer

Git updates the tracked code, **DataSnapshot** and **Results**. Working data and generated files are ignored by Git, so they persist across pulls and branch changes. Each **Run.R** reuses existing working inputs and can overwrite generated results.

| Project | Input reused on a rerun | Generated files |
| --- | --- | --- |
| Career Readiness | `data/processed/career_readiness_master.csv` | `outputs/` |
| Talent Stickiness | `raw_data/` | `saved_data/` |

If the snapshot changed or you need a clean comparison, move the working input listed above and any results you want to keep **outside the repository**. Run **Run.R** again to restore the input from the bundled snapshot. The extension examples read the tracked files directly.

## Start your own work

On the updated **main** branch, choose **Current Branch → New Branch**. Name the branch after your question, such as `compare-school-samples`. Open your study’s **.Rproj** file. Save your new script under **Extensions/** and add a short Markdown note beside it, using the same name. Keep original posters, datasets and reference results intact.

## Share your work

1. Review the changed files in GitHub Desktop. Select your script and note. Leave out personal settings, private data, and temporary output. Write a brief summary and **Commit** to your branch.
2. Click **Publish branch** the first time, then **Push origin** for later commits. If you lack write access to the organization, publish to your fork.
3. Open a **pull request** proposing your branch’s changes to **UofSCEcon/Econ-Scholars → main**. A maintainer can review and merge it. Once merged, the next group receives your work when they pull main.

### Handoff note

Copy these prompts into your note and replace them with details a new student can use. Link the note from the study’s student guide.

```md
# Research question

Who worked on this, and in which term? Which previous result did you start from?

## Run it

Name the RStudio project, script, inputs, extra packages and run order.
Give one expected value, its sample size and where to find it.

## What changed

Describe your change, its effect on the result and any limitations.

## Next step

What remains unresolved? Point to the next file, table or data source.
```

For a new project, use the [project template](Project-Template/README.md). To report a problem, [open an issue](https://github.com/UofSCEcon/Econ-Scholars/issues) with the project name, command, expected result and first error. Remove personal details from logs.

GitHub’s guides cover [cloning](https://docs.github.com/en/desktop/adding-and-cloning-repositories/cloning-a-repository-from-github-to-github-desktop), [syncing forks](https://docs.github.com/en/pull-requests/how-tos/work-with-forks/syncing-a-fork), [pulling and merging](https://docs.github.com/en/desktop/working-with-your-remote-repository-on-github-or-github-enterprise/syncing-your-branch-in-github-desktop) and [publishing branches](https://docs.github.com/en/desktop/making-changes-in-a-branch/managing-branches-in-github-desktop).
