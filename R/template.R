#' Create a GRAMS stimulus selection template
#'
#' Writes an R Markdown file that walks through the full GRAMS stimulus
#' selection workflow: loading the database, defining the design, selecting
#' solutions, anagrams and unsolvables, and saving verified output. Edit the
#' design chunk, then run the document chunk by chunk.
#'
#' @param path Path for the new .Rmd file (default "grams_workflow.Rmd").
#' @param overwrite Overwrite an existing file? (default \code{FALSE})
#' @param open Open the file in RStudio after creating it (default
#'   \code{TRUE} when running interactively).
#'
#' @return The file path, invisibly.
#'
#' @examples
#' \dontrun{
#' create_grams_template()
#' create_grams_template("my_study/stimuli_selection.Rmd")
#' }
#' @export
create_grams_template <- function(path = "grams_workflow.Rmd",
                                  overwrite = FALSE,
                                  open = interactive())
{
  if (file.exists(path) && !overwrite) {
    stop("File already exists: ", path,
         "\nUse overwrite = TRUE to replace it, or choose another path.",
         call. = FALSE)
  }

  dir <- dirname(path)
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)

  # the template, as a raw string: everything between r"---( and )---" is
  # written exactly as it appears, so no quotes or backslashes need escaping
  template <- r"---(---
title: "GRAMS Stimulus Selection"
author: "Your Name"
date: "`r Sys.Date()`"
output:
  html_document:
    toc: true
    toc_float: true
    code_folding: show
editor_options:
  markdown:
    wrap: 72
---

```{r, include=FALSE}
knitr::opts_chunk$set(echo = TRUE, message = TRUE, warning = TRUE)
```

# Overview

**Run the document *chunk by chunk* in RStudio rather than knitting it
in one go.** Edit the example values in each chunk to suit your design.

This document walks through the GRAMS stimulus selection workflow:

1.  **Setup**: load the package and the GRAMS anagram database
2.  **Design**: define the design of your experiment and pre-filter
    solution options
3.  **Solutions**: select solution words, matched across conditions
4.  **Anagrams**: select anagrams for those solutions
5.  **Unsolvable** (optional): generate unsolvable anagrams matched to
    the solvable ones
6.  **Summary**: counts and checks for final set

Several steps open an interactive review window. The document pauses
until you click **Accept** in that window, then continues.

**Note that some steps in this template may take several minutes to
complete.**

# Setup

## Packages

The `grams` and `LexOPS` packages are required and installed from
GitHub.

```{r, message=FALSE, warning=FALSE}
# install LexOPS from GitHub if it isn't installed yet
if (!requireNamespace("LexOPS", quietly = TRUE)) {
  if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
  remotes::install_github("JackEdTaylor/LexOPS")
}

# install grams from GitHub if it isn't installed yet
if (!requireNamespace("grams", quietly = TRUE)) {
  if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
  remotes::install_github("irnewman/grams")
}

# load libraries, install if necessary
library(grams)
library(LexOPS)
library(shiny)
library(DT)
library(miniUI)
library(dplyr)

# set a seed so random sampling is reproducible
set.seed(118)

# folder for saved outputs
project_dir <- "my_grams_study"
```

## Load the GRAMS Database

Stimuli selection requires the GRAMS anagram database (\~80MB), which is
hosted on GitHub. The first time you run this chunk it downloads the
database to a standard location on your computer. Otherwise, it skips
the download and loads your local copy.

```{r}
# download (skipped if already present)
download_grams_database()

# load database
GRAMS_database <- load_grams_database()

# this function returns the download location
# grams_database_path()
```

If you keep a copy elsewhere, replace the chunk above with:
`GRAMS_database <- load_grams_database("path/to/GRAMS_database.rds")`.

# Design

Before selecting any stimuli, define the full design. GRAMS uses these
settings to work out which solution words can support every condition,
so words that would fail at a later stage are never selected. Run
`colnames(GRAMS_database)` to see available columns. Description of
columns is in the package readme at <https://github.com/irnewman/grams>
(note that this is in progress).

## Solution and Anagram Settings

- `filter`: set which values are allowed by setting a value and a range

  - `Zipf = c(3, 6)` would keep solution words with Zipf score (word
    frequency) between 3 and 6

  - `Nwords = 1` keeps words with only 1 solution instead of a range

- `split`: the experimental conditions, specify columns, ranges, and
  names

  - `Length = list(L4 = 4, L5 = 5, L6 = 6)` in the `solutions` list
    would select an equal number of words of 4, 5, and 6 letters

  - `aMLBF = list(hard = c(0.5, 2.0), easy = c(3.0, 4.5))` in the
    `anagrams` list selects a set of anagrams with `aMLBF` values
    between 0.5 and 2.0 for hard to pronounce and 3.0 to 4.5 for easy to
    pronounce

  - Names (L4/L5/L6; hard/easy) are labels that you can change. Ranges
    must not overlap. Leave `split` out of the `design` if you don't
    want any conditions

- `match`: what is kept equal and balanced across the conditions

  - For each `split`, item "sets" will be created and those will be
    matched on certain specified constraints

  - `Zipf = 0.2` constrains solutions to differ in Zipf by no more than
    0.2 within each set

    - For example, an L4 solution is selected with 2.2 Zipf, then L5 and
      L6 must be within 2.0 to 2.4 for that set, but the next set could
      be 3.3, 3.15, and 3.4 (all within 0.2 tolerance)

  - Leave `match` out of the `design` if you don't need matching

- Solution columns have plain names like `MLBF` while anagram columns
  have a leading 'a' like `aMLBF`

## Unsolvable Anagrams

Optional creation of unsolvable anagrams, matched to solvable anagrams.
Set `unsolvables = NULL` to skip this option.

Unsolvable anagrams are letter strings with no valid solution. They are made by changing one or more letters of the solution word's set of letters, so that no dictionary word can be formed from them in any order. The same change is applied to every anagram of that solution, keeping each anagram's letter order. For example, if the solution is flyer and the change is f → v, the anagrams lefry and lfeyr become the unsolvables levry and lveyr. Each unsolvable must also stay close to its anagram on the metrics you choose.

- `match` sets how close each unsolvable anagram must match its solvable
  version

- This uses MLBF instead of aMLBF as it is computing the MLBF score
  directly, not selecting items from the database

## Optional: Custom Exclusions

To exclude words for a reason not covered by the design's filters,
remove them from the database before anything else runs. For example, to
avoid any word containing x, y or z, or to remove specific words:

- `GRAMS_database <- GRAMS_database[!grepl("[xyz]", GRAMS_database$Word), ]`

- `GRAMS_database <- GRAMS_database[!GRAMS_database$Word %in% c("snake", "spider"), ]`

You can add more filters that are specified here. Filter the list of
possible solution words by whichever criteria you like.

## Design Settings

Set the number of items you need per condition (`n_items`). Each item is a matched set with one solution word per solution condition, and one anagram per anagram condition. Then use the filter, split, and match settings to specify the desired stimuli.

```{r}
design <- grams_design(

  n_items = 80,

  solutions = list(
    filter = list(
      Nwords  = 1,            # only one solution
      ULratio = 1,            # all unique letters, no repeated letters
      Vratio  = 0.4,          # vowel proportion
      Zipf    = c(2, 5),
      Length  = 5
    ),
    split = NULL,
    match = NULL
    # split  = list(Zipf = list(low = c(2.0, 3.0), high = c(3.5, 4.5))),
    # match  = list(MLBF = 0.2, GTzero = 0.1)
  ),

  anagrams = list(
    filter = list(Moves = 2),
    split  = list(aMLBF = list(hard = c(0.5, 2.0), easy = c(3.0, 4.5)))
  ),

  unsolvables = list(
    match   = list(MLBF = 0.1),   # tolerance: unsolvable match to solvable
    options = list(
      n_swaps       = 1,          # N letters changed to make it unsolvable
      n_candidates  = 5,          # letter changes offered per solution
      swap_type     = "either",   # or "vowels_only", "consonants_only", "both"
      swap_strategy = "phonetic", # or "random", "weighted"
      keep_order    = TRUE       # FALSE: can rearrange for closer match
    )
  )
)
```

## Check the Design

Prints a summary of the available items, given your settings.

```{r}
check_design(design, GRAMS_database)
```

## Usable Solutions

Filter the solutions words into valid candidates. A word is usable only
if it has at least one eligible anagram in each range. Redefine the
above specifications if insufficient candidates can meet the criteria.

More is better overall, as it will give you more options to filter
below.

```{r}
usable <- find_usable_solutions(design, GRAMS_database)
```

# Solutions

From the `usable` options, generate matched sets based on your design.
If the number generated is lower than your intended `n_items`, revise
your `design` settings and re-run.

Running this chunk will open an interface to review the items where you
can select and deselect certain items. **In the review window** you can
deselect poorly matched items, regenerate them, undo, change which
variables are plotted, and export the plot. Click **Accept** to set your
`solutions`.

**I would highly recommend that you carefully review each set, deselecting and regenerating options that have peculiar solutions. There is no required set size here, but more items here means unsolvable generation is more likely to succeed.**

```{r}
solutions <- select_solutions_for(design, usable, n = 200)
```

Optional plotting of the solutions.

```{r}
plot_solutions(solutions, vars = names(design$solutions$match))
# add further variables to names if others are wanted to visualize
# plot_solutions(solutions, vars = c(names(design$solutions$match), "OLD20"))

# save if desired
# ggplot2::ggsave(file.path(project_dir, "solutions_plot.png"),
#                 width = 10, height = 6, dpi = 300)
```

Save your solution candidates as both `.rds` and `.csv` files.

```{r}
save_stage(solutions, "solutions", project_dir)
```

# Anagrams

From the `solutions`, select suitable anagrams. This runs in two steps.

First, it generates anagrams from the database, based on the solutions
and specifications in the design.

Second, if specified, it will precompute unsolvable anagrams to identify
which anagram options have available unsolvable options, based on the
criteria in the design.

If the failure rate is high, stop the chunk and return to the design
chunk to edit the criteria, re-running each chunk along the way. There
is unfortunately a bit of trial and error with this approach but ideally
will not be too time consuming.

**Note that unsolvable generation can take a few minutes (typically much
shorter though).**

```{r}
pool <- make_anagram_pool(design, solutions, GRAMS_database, n_per_cell = 5)
```

Once successful, filter the anagram pool. This will open the interface.
Click **Apply Sort & Select** to select `n_items`, select all, or
manually choose items.

You can click on the anagrams (blue font) to swap to alternative
options, if desired. Review the generated items carefully. Then click
**Accept Selection** to finish.

```{r}
filtered <- filter_anagrams(pool)
```

Review the selected anagrams and their matched criteria. Export a plot,
if desired. Click **Accept**.

```{r}
anagrams <- review_anagrams(filtered) |> finish_anagrams(pool, design)
```

Optional plotting of the anagrams.

```{r}
plot_anagrams(anagrams, vars = c(names(design$anagrams$split)))

# add further variables to names if others are wanted to visualize
# plot_anagrams(anagrams, vars = c(names(design$anagrams$split), "aOLD20"))

# save if desired
# ggplot2::ggsave(file.path(project_dir, "anagrams_plot.png"),
#                 width = 10, height = 6, dpi = 300)
```

Save your anagram candidates as both `.rds` and `.csv` files.

```{r}
save_stage(anagrams, "anagrams", project_dir)
```

# Unsolvable

This is an optional step, skip if you are not using unsolvable items.

Every solvable anagram gets its own matched unsolvable, so each cell of
your design has the same number of solvable and unsolvable trials.

Click the unsolvable anagrams (in black) to swap them to alternative
options. Choosing an alternative applies the same letter change to all anagrams of that solution.

```{r}
u_pool      <- prepare_unsolvables(anagrams)
u_filtered  <- filter_unsolvable_anagrams(u_pool)
```

Review the selected *unsolvable* anagrams and their matched *solvable*
anagrams. Export a plot, if desired. Click **Accept**.

```{r}
unsolvables <- review_unsolvable_anagrams(u_filtered)
```

Save your unsolvable anagram candidates as both `.rds` and `.csv` files.

```{r}
save_stage(unsolvables, "unsolvables", project_dir)
```

# Output

Save your stimuli to `stimuli.csv` plus a `verification.csv` file that
independently computes all the metrics. This serves as a final check
that item selection worked properly. Review the files yourself and
re-run this template as required.

```{r}
out <- save_stimuli(anagrams, unsolvables, project_dir)
```

If any problems are found in the above chunk, run this:

```{r}
v <- verify_stimuli(anagrams, unsolvables)
View(v[!v$ok, ])
```

# Summary

```{r summary}
# Items, and anagrams per condition (rows: solutions, columns: anagrams)
length(unique(out$stimuli$item_nr))
table(out$stimuli$solution_condition, out$stimuli$anagram_condition)
```

# Session Info

Record package versions so the selection can be reproduced.

```{r session-info}
sessionInfo()
```)---"

writeLines(template, path)
message("Template created: ", path)
message("Edit the design chunk, then run the document chunk by chunk.")

if (open && requireNamespace("rstudioapi", quietly = TRUE) &&
    rstudioapi::isAvailable()) {
  rstudioapi::navigateToFile(path)
}

invisible(path)
}
