[← Getting started](../Getting-Started.md)

# GitHub for returning students

Start with the [one-time clone instructions](../Getting-Started.md#clone-the-repository). The shared version lives on the **main** branch of [UofSCEcon/Econ-Scholars](https://github.com/UofSCEcon/Econ-Scholars).

## Pull updates

**Cloned one project?** A normal pull keeps your selection. You’ll see the history of both studies because they share a repository.

Save your work first. **If you cloned a fork**, open its main branch on GitHub and select **Sync fork → Update branch** if updates are available.

Open your study’s **.Rproj** in RStudio. In the **Terminal** tab, run `git status`. If you see changes you want to keep, [commit them on your own branch](#share-your-work) before switching. Once the working tree is clean, run these commands.

```sh
git switch main
git pull --ff-only origin main
```

To continue an **existing** branch, substitute your branch name below. If you’re starting a new question, [create a branch](#start-your-own-work) instead.

```sh
git switch compare-school-samples
git merge main
```

<details>
<summary>Pull both projects in GitHub Desktop</summary>

Commit your work on your branch. Select **Econ-Scholars** and switch **Current Branch** to **main**. Click **Fetch origin**, then **Pull origin** if it appears. Check **History** for the latest commit.

If you have a work branch, switch back to it. Use **Current Branch → Choose a branch to merge**, select **main** and review the merge.

</details>

If Git reports a conflict, keep both versions and ask a teammate to review it with you. Restart R before rerunning changed code.

<details>
<summary>How does Git keep the download small?</summary>

Git’s [partial clone](https://git-scm.com/docs/git-clone) fetches file contents as needed. [Sparse checkout](https://git-scm.com/docs/git-sparse-checkout) selects your project and the shared materials. The clone command sets `merge.stat=false` in this copy only. That skips a change summary that can download files from the other study. To see recent commits for your project, run `git log -5 --oneline -- .` from its folder.

</details>

### What stays on your computer

Git updates the tracked code, **DataSnapshot** and **Results**. Working data and generated files are ignored by Git, so they persist across pulls and branch changes. Each **Run.R** reuses existing working inputs and can overwrite generated results.

| Project | Input reused on a rerun | Generated files |
| --- | --- | --- |
| Career Readiness | `data/processed/career_readiness_master.csv` | `outputs/` |
| Talent Stickiness | `raw_data/` | `saved_data/` |

If the snapshot changed or you need a clean comparison, move the working input listed above and any results you want to keep **outside the repository**. Run **Run.R** again to restore the input from the bundled snapshot. The extension examples read the tracked files directly.

## Start your own work

From the updated **main** branch, run `git switch -c compare-school-samples` in the RStudio Terminal. Choose a name that describes your question. In GitHub Desktop, use **Current Branch → New Branch**.

Save your new script under **Extensions/** and add a short Markdown note beside it, using the same name. Keep original posters, datasets and reference results intact.

## Share your work

Run `git status` from your study folder and check that you’re on your own branch. In the example below, replace the filenames, summary and branch name with yours. Review `git diff --staged` before committing. Leave out personal settings, private data and temporary output.

```sh
git add Extensions/school-samples.R Extensions/school-samples.md
git diff --staged
```

```sh
git commit -m "Compare school samples across years"
git push -u origin compare-school-samples
```

<details>
<summary>Commit and push with GitHub Desktop instead</summary>

Select only your script and note, write a brief summary and **Commit** to your branch. Click **Publish branch** the first time, then **Push origin** for later commits.

</details>

Open a **pull request** on GitHub proposing your branch’s changes to **UofSCEcon/Econ-Scholars → main**. A maintainer can review and merge it. Once merged, the next group receives your work when they pull main.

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
