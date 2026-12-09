# Ontario University Explorer — Team Guide (Written with AI help)

## 1. Getting started (only do this once)

1. Accept the GitHub invitation to our repository.
2. Make sure you have RStudio and [Git](https://git-scm.com/downloads) installed.
3. Open our GitHub repository, click the green **Code** button and copy the HTTPS URL.
4. Open RStudio and go to **File → New Project → Version Control → Git**.
5. Paste the URL and choose where to save the project on your computer.
6. Click **Create Project**.
7. If prompted, authenticate with GitHub through your browser.

You should now have a local copy of the entire project, including its folders, datasets and scripts. There is no need to create them manually.

## 2. Project structure

| File or folder | What it is for |
|---|---|
| `data/raw/` | Original, unmodified datasets. |
| `data/processed/` | Cleaned datasets ready to use. |
| `scripts/` | R scripts for cleaning and combining datasets. |
| `app.R` | Main Shiny application. |
| `ui.R` | Application layout and appearance. |
| `server.R` | Application functionality and logic. |
| `initial_prototype.R` | Early working version of our application. |
| `README.md` | Project information and instructions. |
| `DATA_SOURCES.md` | Dataset sources and usage information. |
| `.gitignore` | Files that should not be uploaded to GitHub. |
| `.Rproj` | File used to open our RStudio project. |

Always open the project through its `.Rproj` file when working on it.

## 3. What to do every time you work on the project

Follow this order to avoid conflicts and keep everyone's work up to date. These actions are available in the **Git tab in RStudio**.

| Order | Action | What it does |
|---|---|---|
| 1 | **Pull** | Get everyone's latest changes before starting. |
| 2 | **Work** | Edit your assigned files. |
| 3 | **Save and test** | Make sure your changes work. |
| 4 | **Stage** | Select the files you want to upload. |
| 5 | **Commit** | Save your changes with a short description. |
| 6 | **Push** | Upload your changes so everyone can access them. |

Remember: saving a file or committing it does not automatically upload it to GitHub. You must also push.

Example commit messages:

- Cleaned university employment data
- Added tuition comparison graph
- Fixed program selection filter

## 4. General rules and tips

- **Always pull before starting work.** Ideally, finish and push your previous changes before starting a new session.
- Avoid working on the same file at the same time as someone else. Communicate what you are working on.
- Keep original datasets unchanged. Save cleaned versions in `data/processed/`.
- Use descriptive variable names and comments so everyone can understand your code.
- Avoid deleting or renaming shared files without discussing it with the team.
- Only commit files related to your changes.
- Update `DATA_SOURCES.md` whenever you introduce a new dataset.
- Keep the repository private and do not upload passwords or access tokens.
- If Git reports a conflict or an error, ask the group before overwriting anything. Never force push to fix a problem.

## 5. File paths

Always use relative file paths so that the code works on everyone's computer.

**Correct:**

```r
read_csv("data/processed/universities.csv")
```

**Incorrect:**

```r
read_csv("C:/Users/MyName/Documents/universities.csv")
```

Avoid using `setwd()` in shared scripts.

## 6. Running our prototype

Install any required packages if you do not already have them:

```r
install.packages(c("shiny", "tidyverse"))
```

## Quick reminder

**Pull → Work → Save → Test → Stage → Commit → Push**

If something goes wrong, don't panic or delete files. Git keeps a history of committed changes, so we can usually recover previous versions. Ask the group if you are unsure how to proceed.