# Code and data for Modeling Incentive-driven Cooperation in Agricultural Water Use under Unequal Withdrawal Condition.

## Overview

This repository contains the R code and processed data used for model analysis, policy comparison, optimization, and figure generation in the manuscript entitled "Modeling Incentive-driven Cooperation in Agricultural Water Use under Unequal Withdrawal Condition".

The analysis simulates agricultural water allocation under different intake policies, evaluates efficiency and equity, identifies Pareto-optimal solutions, and assesses feasibility under varying hydrologic and demand conditions.

All results in the manuscript can be reproduced using the provided scripts and processed dataset.

---

## Repository structure

* `01_functions_and_simulation.R`
  Core functions and baseline/cooperative simulations

* `02_optimization.R`
  Grid-search optimization and Pareto frontier identification

* `03_feasibility.R`
  Game-theoretic feasibility analysis

* `04_scenario_analysis.R`
  Scenario-based simulations under drought and demand stress

* `release_demand3.csv`
  Processed dataset used in the analysis

---

## Data

The processed dataset `release_demand3.csv` is included and is sufficient to reproduce all results.

Original data sources include:

* Seo et al. (2019) for TANK inflow data
* Yeongsan River Flood Control Station (2021)
* RAWRIS: https://rawris.ekr.or.kr

Some raw data are not redistributed due to source restrictions.

---

## Requirements

R (tested on R 4.4.3)

Required packages:

```r
install.packages(c(
  "dplyr","ggplot2","readr","ggforce","ggrepel",
  "ggExtra","gridExtra","tidyr","lubridate",
  "patchwork","forcats"
))
```

---

## How to run

Run scripts in the following order:

```r
source("01_functions_and_simulation.R")
source("02_optimization.R")
source("03_feasibility.R")
source("04_scenario_analysis.R")
```

---

## Output

The scripts generate:

* profit and equity summaries
* Pareto frontier and optimal solutions
* feasibility results
* scenario analysis results
* figures used in the manuscript

---

## Contact

Jiheun Kim / jkim234@ncsu.edu
