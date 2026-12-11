# Provisional Citizenship: Migrants and Voter-Roll Revision

STAT 5200 final paper. Author: Abishek Nippani. Last updated: 11 December 2026.

**Question.** Did Bihar's 2025 Special Intensive Revision (SIR) of the electoral rolls reduce enrolment and votes more in constituencies with more male out-migration?

**Design.** A continuous-exposure event study on 235 assembly constituencies (ACs) in 37 districts, elections 2015, 2020 and 2025, with:
- a within-district design;
- a stage split of the change in the roll;
- village-level regressions.

The paper is `paper/main.pdf`.

## How to run

```
Rscript run_all.R
```

Run it from this folder. It takes about 10 seconds with R 4.5.1 and needs these packages:
- data.table, fixest, sandwich, fwildclusterboot, HonestDiD, DIDHAD, YatchewTest, StuteTest, ggplot2.

`run_all.R` runs the pipeline in order:

| File | What it does |
|---|---|
| `code/00_setup.R` | Packages, paths, constants, and the one estimation function (`fit`): OLS with fixed effects, CR3 SEs clustered by district with t(G−1), wild cluster bootstrap. Sourced by every script. |
| `code/01_analysis.R` | Every estimate in the paper, written to `output/estimates/*.csv`: event study, within-district gap design, stage split, decomposition, HonestDiD, did_had diagnostics with Yatchew and Stute linearity tests, village regressions. |
| `code/02_tables.R` | LaTeX tables in `output/tables/*.tex`, read by the paper. |
| `code/03_figures.R` | The two figures in `output/figures/*.pdf`. |

At the end, `run_all.R` copies the tables and figures into `paper/tables/` and `paper/figures/`, so the paper folder is self-contained and compiles on Overleaf.

To rebuild the paper:

```
cd paper && latexmk -pdf main.tex
```

## Data

The pipeline starts from three analysis files in `data/`. They are not committed; see `data/README.md`.

| File | Unit | Contents |
|---|---|---|
| `ac_panel.csv` | AC × election (705 rows) | electors, votes and turnout by sex; the two migration measures; 2011 controls |
| `ac_cross.csv` | AC (235 rows) | 2020–25 changes; the roll at each stage of the SIR; the SIR deletion rate |
| `village.csv` | village (15,871 rows) | deletion rates from the SIR lists and the village SECC–Census gap |

## Data creation (internal use only)

`data_creation/make_analysis_data.R` builds the three files from the project's cleaned data. The scripts that built those cleaned data are copied in `data_creation/pipeline/` for reference:
- the ECI and Census build;
- the SECC–Census gap;
- booth counts;
- the booth-to-village link;
- the scrapers that digitised the deletion lists and draft-roll covers.

They need raw files that are not shared: SHRUG, Census tables, and ECI PDFs. No file in this repository contains elector names or EPIC numbers.

## Folders

```
run_all.R           master script
code/               00_setup, 01_analysis, 02_tables, 03_figures
data/               analysis datasets (git-ignored)
data_creation/      internal: builds data/ from the raw project data
output/             estimates (csv), tables (tex), figures (pdf)
paper/              main.tex, sections/, refs.bib, tables/ and figures/ (copies of output/), main.pdf
```
