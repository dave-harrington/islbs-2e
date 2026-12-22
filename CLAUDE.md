# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

Source for *Introductory Statistics for the Life and Biomedical Sciences (2e)* (ISLBS), an OpenIntro-affiliated statistics textbook. It's a [Quarto](https://quarto.org/) book: chapters are `.qmd` files (Markdown + embedded R) at the repo root, rendered to HTML (and optionally PDF) via `_quarto.yml`. The first edition lives at a separate repo, `oi_biostat_text`.

## Commands

- `quarto render` — render the full book to `_book/` (HTML by default; this is what CI runs).
- `quarto render <chapter>.qmd` — render a single chapter for a quick check.
- `quarto preview` — live-reloading local preview server.
- There is no test suite, linter, or package build — "correctness" here means the book renders without errors and the embedded R code executes cleanly.

CI (`.github/workflows/build_book.yaml`) runs `quarto render` and deploys `_book/` to Netlify, but its triggers are currently all commented out (manual/disabled), so pushes do not currently auto-deploy.

## Architecture

**Chapter files** (`intro-to-data.qmd`, `probability.qmd`, `random-variables.qmd`, etc.) are listed in reading order under `book.chapters` in `_quarto.yml`; that list is the source of truth for book structure, not file order on disk. Appendices (`exercise-solutions.qmd`, `distribution-tables.qmd`, `references.qmd`) are listed separately under `book.appendices`.

**Shared R setup**: every chapter's first chunk does `source("_common.R")`. `_common.R` loads the full stack of R packages used throughout the book (tidyverse, tidymodels, infer, openintro, etc. — the full list is mirrored in `DESCRIPTION`), sets a global seed, configures knitr/kableExtra output options, and sets ggplot2 default themes/colors (via `openintro::IMSCOL`) so plots look consistent across chapters. `.Rprofile` also sources `_common.R` so interactive chunk-by-chunk work in RStudio picks up the same settings. Package dependencies for the whole project should be added to both `_common.R` (the `library()` calls) and `DESCRIPTION` (`Imports`).

**End-of-chapter exercises** live in `exercises/` as separate `_NN-ex-<chapter>.qmd` files (and `_NN-sa-<chapter>.qmd` for solutions) and are pulled into the corresponding chapter or `exercise-solutions.qmd` via Quarto's `{{< include exercises/... >}}` directive, not by normal chapter authoring. Not every chapter has its exercises written yet — check `_quarto.yml`/`OUTLINE.md` for what's in development.

**Data**: `data/` holds both raw datasets and paired `<dataset>_load.R` / `<dataset>.R` scripts that fetch, clean, and `save()` a dataset to a `.Rdata` file (e.g. `portland_trees_load.R` produces `pdxTrees_parks_sample.Rdata`). Chapters load the pre-built `.Rdata` rather than re-running the fetch/clean step at render time. When adding a new dataset, follow this same pattern: a loader script in `data/` plus the resulting `.Rdata` committed alongside it.

**Book-wide state**: `OUTLINE.md` tracks the working chapter/section outline and which chapters are still "in development" — check it before assuming a chapter section exists. `helpers/` contains standalone helper R scripts (blocking, dotplots, sampling illustrations) that are not currently sourced from any chapter — treat them as reference/scratch material rather than a live dependency.

**Rendering artifacts to leave alone**: `_book/`, `_freeze/` (Quarto's execution cache, keyed by `execute: freeze: auto` in `_quarto.yml`), and `.quarto/` are generated; only `_book/` and most cache dirs are gitignored (`_freeze/` is also gitignored despite being present in the working tree). Files prefixed `unused_*` (`unused_code_dph.Rmd`, `unused_code_jvu.Rmd`, `unused_text.qmd`) are scratch/deprecated content kept for reference, not part of the built book.

## Style conventions (from README.md)

The book enforces specific terminology consistently: "dataset" (one word), "data frame" (two words), "Type I error", "box plot" (two words), "bar plot" (two words), "scatterplot" (one word).

## Authoring conventions (learned from proofing Chapter 2)

- **Index entries**: place `\index{...}` immediately *before* the bolded term it indexes (e.g., `\index{cluster sample}**cluster sample**`), not after — trailing `\index{}` leaves a stray space before punctuation. For a term plus a sub-entry, use two separate commands: `\index{x}\index{sample!x}`, never `\index{x}{sample!x}`.
- **Footnotes**: put the pandoc footnote after the sentence's period, with no space: `...participants.^[Note text.]`. Footnotes use `^[...]`, not LaTeX `\footnote{}`; links inside them use Markdown `[text](url)`, not `\href`.
- **Chapter terms lists**: each chapter builds its key-terms vector across several chunks. Only the first chunk starts fresh (`terms_chp_N <- c(...)`); later chunks must append (`terms_chp_N <- c(terms_chp_N, ...)`). Entries should match the terms bolded in the text, with no duplicates.
- **Example headings**: `### Example: <Title> {#sec-...}` — no closing `###`. Don't rename existing section IDs without searching other chapters for `@sec-` references to them (some misspelled IDs, e.g. `sec-sampling-from-a-populaton`, are referenced elsewhere).
- **Bibliography**: corporate/group authors in `book.bib` take double braces (`author = {{Study Group Name}}`) so they aren't parsed as personal names. Every `@key` cited in a chapter must exist in `book.bib`.
- **Figures**: for multi-panel figures, use a single `fig-cap` string plus `layout-ncol`; a YAML-list `fig-cap` caused an obscure `readLines`/`partition_yaml_front_matter` render failure. Chunk options are bare values (`fig-pos: H`, no trailing punctuation). Text refers to panels as "left panel"/"right panel" to match the layout.
- **R code in chapters**: use the native pipe `|>`, not `%>%`. Don't shadow base functions with object names (e.g., use `samples_df`, not `sample`). Load each `.Rdata` file once per chapter.
- **Quotes**: use straight double quotes `"..."` in prose, never backticks as quotation marks.
- **Numbers in text**: when prose reports figures derived from a table (percentages, differences, ratios), state the counts and the arithmetic (e.g., "7.7% (41 of 530)", "14.3/8.8 = 1.62") and make sure they match the table.

## Proofing workflow

- Make fixes on a branch off the working branch; commit only the files intentionally edited (the working tree often has unrelated uncommitted changes — leave them alone).
- Leave judgment calls (wording, factual claims needing a source check) for the author as flagged notes rather than silently changing them.
- After edits, render the chapter (`quarto render <chapter>.qmd --to html`) and confirm it succeeds; also check the PDF build (`--to pdf`) before release, since LaTeX-specific issues (`\index`, `data-latex`, `fig-pos`) won't show in HTML.

## R code style

The author formats code with styler (tidyverse style) via Cmd-Shift-A in RStudio. When proofing a chapter:

- Run `Rscript -e 'styler::style_file(c("<chapter>.qmd", "exercises/_NN-ex-<chapter>.qmd"))'` — it restyles only R chunks, not prose.
- Run `Rscript -e 'lintr::lint("<chapter>.qmd")'` (if lintr is installed) and report remaining issues (object names, line length, unused variables) in the proofing notes rather than fixing them all silently.
- Commit styler changes in a **separate commit** from content/editorial fixes, so the author can review each on its own.
- Re-render the chapter after styling to confirm nothing broke.
