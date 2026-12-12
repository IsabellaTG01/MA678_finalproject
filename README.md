# Does starting further back cause a worse finish? Grid position and finishing position in Formula 1 (2014–2020)

Final project for an applied statistical modeling course. The project asks a causal question:

> **If a driver starts one grid place further back, how many places worse do they finish, holding the car's and driver's pace fixed?**

Grid position and finishing position are both driven by pace, so a plain regression of finish on grid mostly measures how fast the car is. To separate the effect of the grid slot itself, the analysis controls for qualifying position and car pace. What is left to identify the effect is grid moves that do not reflect pace, mainly grid penalties and pit-lane starts. The unit of observation is one driver in one race.

## Data

- **Source:** the [`f1dataR`](https://cran.r-project.org/package=f1dataR) R package, which reads race results, qualifying results and season schedules from the Jolpica/Ergast F1 API.
- **Seasons:** 2014–2020 (the turbo-hybrid era up to the 2021 rule changes).
- **Variables built in the script:** grid and qualifying position, finishing position (missing for DNFs), DNF flag, pit-lane start, grid − quali gap (penalties), qualifying pace (car pace = team's gap to pole, driver pace = gap to teammate), street-circuit flag, and a leave-one-season-out overtaking index for each track.

The first run downloads the data and caches it in `data/` and `f1_cache/`. Later runs read the cache. Delete `data/f1_raw_combined.rds` to pull the data again.

## Requirements

R and these packages. The script installs any that are missing.

| Package | Used for |
|---|---|
| `f1dataR` | data download |
| `tidyverse` | cleaning and plots |
| `factoextra` | PCA plots |
| `fixest` | fixed-effects regressions, clustered SEs, tables |

## How to run

Open the RStudio project (or set the working directory to this folder), then run in the same R session:

```r
source("f1_analysis.R")    # full analysis: data, EDA, PCA, models, diagnostics
source("latex_numbers.R")  # optional: prints every number the report needs
```

`latex_numbers.R` reuses objects that `f1_analysis.R` creates, so run it second, in the same session.

### What each section of `f1_analysis.R` does

| Section | What it does | Report section |
|---|---|---|
| 0. Setup | Packages, colours, output folders | |
| 1. Data pull | Downloads results, qualifying and schedules once, then caches them | Data |
| 2. Cleaning | One cleaned dataset (`data/f1_clean.rds`): DNFs, pit-lane starts, pace and track features | Data |
| 3. EDA | Plots 2–6: mean finish by grid, positions gained, DNF rate by grid, grid − quali, grid–finish correlation by track | EDA, Missing data |
| 4. PCA | PCA of the pre-race covariates (car pace, driver pace, grid gap, overtaking index, street) | EDA (PCA) |
| 5. Models | m0–m3, IPW (m4), track-specific slopes (m5), regression table, coefficient plot, readout | Models, Results |
| 6. Model criticism | Residuals vs fitted and normal QQ plot for the main model | Model criticism |

## Methods in brief

All models are linear regressions of finishing position, fitted with `fixest::feols`. Standard errors are clustered by race.

| Model | Specification |
|---|---|
| **m0** naive | `finish ~ grid` |
| **m1** | `+ quali_pos` |
| **m2** | `+ circuit` fixed effects |
| **m3** main | `+ constructor × season` fixed effects (car pace) |
| **m4** IPW | m3 weighted by inverse probability of finishing |
| **m5** track slopes | m4 with a separate grid slope for each circuit (`grid × circuit`), plus a Wald test of equal slopes |

- **Confounding:** pace (car and driver) affects both grid and finish. Qualifying position and constructor × season fixed effects stand in for pace, and circuit fixed effects absorb differences between tracks. The grid coefficient is identified from grid ≠ quali cases.
- **Missing data:** finishing position is missing for drivers who did not finish (DNF). The DNF rate varies with grid position, so finishers are not a random subset (not MCAR). Under a missing-at-random assumption, a logistic model gives each starter's probability of finishing from grid, quali, constructor, season and circuit. Finishers are weighted by the stabilised inverse of that probability, with the top 1% of weights trimmed. Weight checks (mean, effective sample size, weighted vs. unweighted mean grid) are printed.
- **Track heterogeneity:** m5 lets each track have its own grid effect, as suggested by the course instructor.
- **Model criticism:** residual diagnostics for m3, with notes on the bounded outcome.

## Outputs

Running the script creates these folders. To compile the report, upload `figs/` and `tables/` to Overleaf next to `f1_report.tex`. Every figure below is used in the report.

| File | Content | Report section |
|---|---|---|
| `figs/02_mean_finish_by_grid.png` | Mean finish by grid slot (95% CI) | EDA |
| `figs/03_positions_gained.png` | Positions gained/lost | EDA |
| `figs/04_dnf_by_grid.png` | DNF rate by grid position | Missing data |
| `figs/05_grid_minus_quali.png` | Grid − quali (penalties) | EDA |
| `figs/06_track_correlation.png` | Grid–finish Spearman correlation by track | EDA |
| `figs/pca_scree.png`, `figs/pca_variables.png` | PCA scree plot and loadings | EDA (PCA) |
| `figs/07_grid_coefficient.png` | Grid coefficient across m0–m4 | Results |
| `figs/10_grid_slope_by_track.png` | Track-specific grid slopes (m5) | Results |
| `figs/08_resid_vs_fitted.png`, `figs/09_resid_qq.png` | Residual diagnostics | Model criticism |
| `tables/main_models.tex` | Regression table m0–m4 (loaded by the report with `\input`) | Results |
| `tables/latex_numbers.txt` | Every number the report needs, labelled by section (from `latex_numbers.R`) | All |
| `data/*.rds` | Raw and cleaned data (cache) | |

## Repository contents

```
f1_analysis.R      main analysis script
latex_numbers.R    collects numbers for the LaTeX report
README.md
```

`data/`, `f1_cache/`, `figs/` and `tables/` are generated by the scripts.

## Use of AI tools

Claude (Anthropic) was used as a support tool to help write and debug the R code, to produce the LaTeX report template, and to check the report against the assignment requirements and against the models in the code. The research question, the data, the modelling decisions (including the IPW and track interaction suggested by the instructor) and the interpretation are the author's own. All analysis was run by the author, and all AI-assisted code and text was reviewed and edited by the author. See the statement at the end of the report for the full version.
