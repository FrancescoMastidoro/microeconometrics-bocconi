# Microeconometrics Assignments

Code from the Microeconometrics course at Bocconi University (MSc in Economic and Social Sciences, 2024-25).

## Authors

- **Stefano De Bianchi**
- **Francesco Mastidoro**
- **Van Anh Nguyen**

## Contents

### PS1: Experiments and Randomization Inference

- **`ps1-experiments/`**: Stata code for experimental vs. non-experimental comparisons (LaLonde replication), Lasso/double-selection methods, and randomization inference.

### PS2: Difference-in-Differences

- **`ps2-did/`**: Stata and R code replicating Wolfers (2006) on divorce law reforms.
  - Two-way fixed effects estimation with state and year FE
  - Staggered adoption diagnostics using `twowayfeweights` (de Chaisemartin & D'Haultfoeuille, 2020)
  - Goodman-Bacon decomposition via `bacondecomp`
  - Event study specifications

### PS3: Regression Discontinuity Design

- **`ps3-rdd/`**: Stata and R code implementing sharp RDD analysis.
  - Local polynomial estimation with `rdrobust`
  - Bandwidth selection and sensitivity analysis
  - Density/manipulation tests

## Tools Used

- **Stata**: Primary analysis
- **R**: Supplementary analysis and visualization
