# Explainable career recommender

Weeks 1-8 code: data acquisition, tidying and first exploratory analysis in R.

## How to open

Open this folder in RStudio or VS Code, or `setwd()` to it. `here::here()` finds the project root from the
`.git` folder, so paths work even if R starts inside `R/`. Check with `here::here()`.

## Run order

1. `R/00_setup.R` -- installs packages, creates folders
2. `R/01_download_data.R` -- downloads O*NET and BLS OEWS into `data/raw/`
3. `R/02_tidy_onet.R` -- builds tidy tables in `data/tidy/`
4. `R/03_eda_pilot.R` -- pilot plots in `output/figures/`
5. `R/04_candidate_options.R` -- data-driven list of many career options per qualification, with
   optional preference filters (edit the SETTINGS block at the top); writes `output/candidate_options_all.csv`
6. `R/05_onet_overview.R` -- descriptive tour of the whole O*NET database (what each table rates, Job Zones,
   RIASEC interests, education, skills, hot technologies); figures `05a`-`05g` in `output/figures/`
7. `R/06_logistic_model.R` -- logistic-regression recommender plus a simple test with 120 simulated users
   (no participants needed); writes `output/model_comparison.csv`, `model_coefficients.csv` and a figure
8. `R/07_pay_and_satisfaction.R` -- pay by education and Job Zone, which skills track pay, and O*NET work
   values (a stand-in for job satisfaction) against number of tasks and pay; figures `07a`-`07f`
9. `R/08_insights_page_data.R` -- builds `app/insights-data.js`, the data for the Data insights page

## Tests and daily CI

`tests/testthat/` holds the checks: tidy tables have the right shape and scales, results files are in range,
the main findings still hold (e.g. Critical Thinking among the top pay correlates, the logistic model beating
the similarity baseline), every figure was saved, and the data inside `app/index.html` is complete.

Run them locally after the scripts: `Rscript tests/run_tests.R`

`.github/workflows/daily-tests.yml` runs scripts 00-08 and then the tests on GitHub Actions every day at
00:00 UTC, on every push and pull request to `main`, and on demand from the Actions tab. Figures and results
from each run are kept for 14 days as the `pipeline-output` artifact.

## Web pages

Open `app/index.html` in any browser. Two linked pages share one navigation bar:

- **Career Options Finder** (`app/index.html`): one self-contained file with the O*NET and BLS data built in;
  uses the same scoring and near-duplicate filter as script 04.
- **Data insights** (`app/insights.html`): pay by education, Job Zone and interest; which skills track pay;
  work values (satisfaction proxy) against tasks and pay; a tour of the database; occupation interest profiles.
  It reads `app/insights-data.js`, so keep the two files together. Re-run script 08 to refresh it.

## Status

Scripts 01 and 02's inputs were checked against the downloaded O*NET 29.3 and BLS OEWS May 2024 files
(column names, scale IDs, work-context element names, pilot SOC codes). They have not been executed in R
by the author, so read the console output and report any error.

Script 06 was written after its logic was replicated in Python on the same O*NET/BLS files (expected
precision@5: similarity only about 0.53, filter about 0.65, logistic regression about 0.65; AUC about 0.65,
0.71, 0.72). R uses a different random generator, so expect similar but not identical numbers.
The simulated users answer by rule, so the test checks the pipeline, not what real people think.

All scripts (00-08) were run end to end on 2026-11-27 with R 4.6.1, O*NET 29.3 and BLS OEWS May 2024, and
completed without errors (830 occupations with a BLS median wage; 973 of 1016 O*NET codes matched to wages).

## Notes

- O*NET 29.3 has no "Structured versus Unstructured Work" work-context element; autonomy is captured by
  "Determine Tasks, Priorities and Goals" and "Freedom to Make Decisions" instead.
- BLS top-codes some wages as "#" (e.g. pathologists' annual mean); these become NA.
- Clinical laboratory technologists (29-2011) are reported by BLS only at the broad level (29-2010);
  the tidy script falls back to the broad group wage and records `wage_source`.

## Not in this repository

`data/raw/` (O*NET and BLS downloads), `data/tidy/` and `output/` are ignored; script 01 and 02 re-create them.

## Data sources

- O*NET database: https://www.onetcenter.org/database.html
- BLS OEWS national tables: https://www.bls.gov/oes/tables.htm
