# PWC-MCMC-CDAT

Replication resources for the Modern Modeling Methods 2026 project, "A Bayesian Multidimensional Approach to Modeling Rater Heterogeneity in Comparative Judgment Data."

## Getting Started

This repository is organized to be used from the top-level folder in RStudio. After cloning or downloading the repository, open RStudio and create a new project from the existing directory that contains this README. The `.Rproj` file is intentionally not stored in GitHub, so each user can create their own local RStudio project file.

Most scripts use the `here` package to build paths from the project root. For that reason, run the files from the top-level project folder, not from inside `Analysis`, `Data`, or another subfolder.

Install the main R packages before running the analyses:

```r
install.packages(c(
  "MCMCpack", "bayesplot", "coda", "ggplot2", "tidyverse",
  "posterior", "here", "bayestestR", "pheatmap", "ggrepel",
  "patchwork", "psych", "brms", "rstan", "dagitty", "ggdag",
  "gganimate", "gifski", "readxl", "writexl"
))
```

Some packages, especially `rstan` and `brms`, may require a working C++ toolchain. The main MCMCpack analyses can be run without first running the Stan replication.

## Folder Guide

`Analysis/` contains the main reproducible analysis files. Start here.

`Data/` contains the paired-comparison data objects and source comparison file used by the analyses.

`Stan/` contains the Stan model files used by `Analysis/RStan Replication.Rmd`.

`Out/` is the output cache. The folder is kept in the repository with `Out/.gitkeep`, but the generated files inside it are ignored because they include large model objects, rendered reports, figures, and intermediate summaries.

`Presentation/` contains the Quarto RevealJS slide source, rendered slide files, and presentation assets.

`Archived/` contains earlier or exploratory scripts retained for provenance. These are not the recommended entry points for replication.

`rsconnect/`, if present in a local copy, contains RPubs/RStudio deployment metadata. It is not required to reproduce the analyses.

## Recommended Analysis Order

Start with:

```text
Analysis/PWC MCMCpack CDAT.Rmd
```

This is the main analysis document. It loads `Data/pairDataCDAT.Rda`, fits the 1D, 2D, and 2D-DP MCMCpack paired-comparison models, checks convergence, computes posterior summaries, runs posterior predictive checks, and writes many cached objects to `Out/`.

The main document is written to reuse existing files in `Out/` when they are available. On a fresh clone, `Out/` will be empty except for `.gitkeep`, so the models will be fit and saved locally the first time you run the document. These runs can take time.

After the main analysis has created the cached model objects, the model-specific companion files can be run:

```text
Analysis/PWC 1d MCMCpack CDAT.Rmd
Analysis/PWC 2d MCMCpack CDAT.Rmd
Analysis/PWC 2dDP MCMCpack CDAT.Rmd
```

These files load the saved model objects and summaries from `Out/` and produce focused diagnostics, posterior summaries, and plots for each model.

For the selected-raters comparison, run:

```text
Analysis/Selected Raters Models.Rmd
```

This uses the same project data source but restricts the analysis to the selected raters. It writes selected-rater model objects and summaries to `Out/`.

After both the main and selected-rater models have been run, use:

```text
Analysis/Summary Table.R
```

This combines saved posterior summaries into CSV tables in `Out/`.

## Stan Replication

The Stan replication is in:

```text
Analysis/RStan Replication.Rmd
```

It uses:

```text
Stan/pwc_1d.stan
Stan/pwc_2d.stan
```

Run the main MCMCpack analysis first, because the Stan document compares Stan estimates to MCMCpack summary objects saved in `Out/`. The Stan fit objects are also saved to `Out/` and are intentionally not tracked in GitHub.

## Other Analysis Files

`Analysis/Model DAGs.Rmd` creates model diagrams.

`Analysis/Percent Agreement.R` examines pairwise rater agreement and its relationship to posterior gamma estimates.

`Analysis/Percent Correct High Medium Low Group Combos.R` summarizes posterior predictive accuracy by item-quality grouping.

`Analysis/MCMC Walk Animation 2D.R` creates animations and posterior-density comparisons. It depends on saved MCMCpack and Stan outputs in `Out/`.

## Presentation Files

The slide deck source is:

```text
Presentation/Bayesian Multidimensional CJ.qmd
```

The deck depends on analysis outputs saved in `Out/`, so run the analysis workflow before rendering the presentation from a fresh clone.

## Version-Control Notes

Generated outputs, hidden local files, and local RStudio project files are intentionally ignored. In particular, the repository keeps the `Out/` folder structure but does not track the files generated inside `Out/`.

This means a fresh clone contains the source files and data needed to rerun the workflow, but not the full set of local cached model fits and rendered output files.
