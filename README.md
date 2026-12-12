# Predicting NBA Game Outcomes from Pre-Game Ratings

**Question:** Do pre-game stats (RAPTOR ratings, Elo ratings and Elo win probabilities) help explain who wins an NBA game and how close it is?

A regression and hypothesis-testing project in R, written for the *Algorithmic Thinking for Data Analysis* course by Ankur Ahir.

## What's in here

| Path | Contents |
|---|---|
| `nba_regression_analysis.R` | Data cleaning, t-tests, linear regression, and diagnostics (VIF, RESET, Breusch-Pagan, White, Shapiro-Wilk, robust standard errors) with ggplot2 charts |
| `data/nba_elo_2020.csv` | 342 games from the 2019–20 NBA season with pre-game Elo, CARM-Elo and RAPTOR ratings and final scores |

## How to run

1. Install R (4.x) and the packages:
   ```r
   install.packages(c("ggplot2", "dplyr", "car", "lmtest", "sandwich"))
   ```
2. Open R or RStudio with this folder as the working directory, then:
   ```r
   source("nba_regression_analysis.R")
   ```

## Data source

The data is a subset of FiveThirtyEight's [NBA Elo and RAPTOR forecasts](https://github.com/fivethirtyeight/data/tree/master/nba-forecasts), published under the [Creative Commons Attribution 4.0 licence](https://creativecommons.org/licenses/by/4.0/).
