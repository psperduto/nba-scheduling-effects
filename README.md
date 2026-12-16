# NBA Scheduling Effects on Team Performance

**Preston Sperduto | M.S. Statistics & Data Science, Binghamton University**

## Overview

Does the NBA schedule influence team performance after accounting for differences in team quality? This research investigates the explanatory, practical, and predictive effects of rest, travel, circadian disruption, schedule congestion, and player workload using 20 seasons of NBA data.

The primary outcome is home-team scoring margin. The analysis separates statistical significance from practical effect size and out-of-sample predictive value.

## Key findings

- Recovery and circadian disruption independently contributed explanatory power after controlling for dynamic team quality and other scheduling factors (bootstrap p = 0.0025 and 0.0380, respectively).
- Reversing which team faces a back-to-back disadvantage was associated with a 2.90-point swing in expected scoring margin (pointwise 95% HAC confidence interval: 1.75 to 4.06 points).
- Scheduling was associated with an average absolute margin effect of 0.76 points and an average absolute win-probability change of 2.21 percentage points under standardized reference conditions.
- The largest estimated within-season scheduling disparity was 1.858 expected wins.
- Scheduling predictors improved held-out performance across elastic net, random forest, and XGBoost (reported adjusted p = 0.0018). Additional workload features did not significantly improve final test performance.
- Sensitivity analysis reported 100% directional agreement and 97% significance agreement across analytical perturbations.

## Data and feature engineering

ESPN data were acquired through `hoopR` in R and stored in SQLite. The source dataset spans 2005–06 through 2024–25.

| Data component | Records |
| --- | ---: |
| NBA games | 25,746 |
| Team box scores | 51,464 |
| Player box scores | 689,532 |
| Play-by-play events | 11,721,340 |

A total of 499 candidate pregame predictors were constructed, including:

- Rest and recovery: days and hours between games, back-to-backs.
- Congestion: games played over rolling time windows.
- Travel: Haversine distance, direction, cumulative mileage, distance from home arena.
- Circadian disruption: clock advances and delays, biological tipoff time, residual circadian burden.
- Dynamic fatigue: exponentially decaying game and travel exposures with alternative recovery half-lives.
- Player workload: expected minutes, historical player fatigue, concentration of minutes, and effective rotation size.

Exploratory analysis examined 26 selected scheduling features using PCA and scheduling archetypes.

## Statistical methodology

1. Nested regression models assessed incremental explanatory power using groupwise tests, HAC inference, bootstrap inference, and Holm adjustment.
2. Sequential team-quality models compared Elo, margin-weighted Elo, Glicko, Gaussian Bayesian ratings, and continuous-margin rating specifications with adaptive home advantage.
3. Quality-adjusted regression and planned contrasts quantified scheduling associations in scoring-margin units.
4. Generalized additive models assessed nonlinear relationships.
5. Elastic net, random forest, and XGBoost evaluated predictive value using chronological training, validation, and final test partitions.
6. Predictability, computability, and stability (PCS) analysis assessed sensitivity to model specifications, fatigue half-lives, team-quality controls, disrupted seasons, and inference settings.

## Results

### Independent scheduling contributions

Recovery provided the largest independent scheduling contribution; circadian disruption also remained statistically supported. The incremental explanatory power was modest relative to team quality.

![Independent scheduling contributions](docs/figures/independent-contributions.png)

### Practical effects on scoring margin

| Contrast | Estimated points | Pointwise 95% HAC CI |
| --- | ---: | ---: |
| Away back-to-back (own margin) | -1.73 | [-2.43, -1.02] |
| Home back-to-back | -1.18 | [-1.96, -0.40] |
| Home clock advance versus delay | -0.77 | [-1.25, -0.28] |
| Back-to-back disadvantage reversal | +2.90 | [1.75, 4.06] |

![Robust scheduling effect estimates](docs/figures/margin-effects.png)

### Competitive scheduling disparities

Model-implied changes in win probability depend on baseline expected scoring margin. Estimated scheduling advantages can accumulate across a season, although the analysis does not reconstruct feasible alternative schedules.

![Scheduling effects on win probability](docs/figures/win-probability.png)

![Franchise-season scheduling advantages](docs/figures/franchise-season-advantages.png)

### Held-out predictive performance

Final test RMSE (points; lower is better):

| Algorithm | Quality only | Quality + scheduling | Quality + scheduling + workload |
| --- | ---: | ---: | ---: |
| Elastic net | 13.7599 | 13.6916 | 13.6822 |
| Random forest | 13.9083 | 13.7461 | 13.7439 |
| XGBoost | 14.3455 | 13.9198 | 13.9180 |

Scheduling improved predictions, but the gains were modest. More complex nonlinear scheduling specifications also yielded negligible improvements over the linear benchmark.

### Robustness and uncertainty

The PCS analysis evaluated 20 analytical perturbations and 100 perturbed constants. The estimated back-to-back disadvantage reversal ranged from 2.223 to 3.416 points across the reported specifications.

![Uncertainty in extreme scheduling advantages](docs/figures/extreme-advantages.png)

## Repository structure

| Path | Purpose |
| --- | --- |
| `R/` | Data acquisition, database, preprocessing, and validation helpers |
| `analysis/` | Numbered research scripts and R Markdown analyses |
| `research/` | Historical data audit and feature engineering investigation |
| `docs/figures/` | Selected figures from the final research presentation |
| `renv.lock` | Recorded R package dependencies |
| `sports_scheduling.Rproj` | RStudio project configuration |

## Reproducibility

The numbered scripts in `analysis/` document the research pipeline, from acquisition and feature engineering through final evaluation. The repository includes `renv.lock`; restore the recorded R dependencies with `renv::restore()` after installing `renv` if needed.

The original SQLite database, raw datasets, and intermediate model outputs are not distributed with this repository. Full reproduction requires acquiring the source data and regenerating the required intermediate files. A clean end-to-end execution has not been verified for this public source-only release.

## Limitations

This is an observational analysis, not a causal estimate of schedule interventions. Geographic displacement approximates actual travel, fatigue and workload variables are proxies, and estimated team quality introduces uncertainty. Standardized scheduling reference conditions are not necessarily feasible alternative NBA schedules.

## Technologies

R, SQL/SQLite, hoopR, renv, R Markdown, statistical regression, robust inference, resampling, dynamic ratings, generalized additive models, elastic net, random forest, and XGBoost.
