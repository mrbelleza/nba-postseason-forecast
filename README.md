# 🏀 NBA Postseason Forecast Engine (Monte Carlo Simulation in R)

A vectorized Monte Carlo simulation engine built in R to estimate regular-season win distributions and **Top-10 postseason qualification probabilities** (Play-In Tournament + Playoffs) across the NBA's Eastern and Western Conferences.

![2026-27 NBA Postseason Forecast](nba_postseason_forecast_20261215.png)

---

## 📌 Overview

Unlike discrete point-scoring championships, predicting NBA postseason qualification requires modeling paired comparisons across an 82-game schedule and resolving multi-team tiebreakers directly at the **10th-seed cutoff** in each conference.

This pipeline ingests official game schedules and box scores via `hoopR`, stores interoperable datasets in Apache Parquet (`.parquet`), estimates time-decayed team strengths using a regularized Simple Rating System (SRS), and simulates the remaining regular season **100,000 times** via matrix incidence multiplication.

---

## 🧮 Mathematical Formulation

### 1. Possession-Adjusted Margins & Garbage-Time Dampening
For every completed regular-season game $t$ between home team $H$ and away team $A$, possessions are estimated via Dean Oliver's formula ($\text{FGA} + 0.44 \cdot \text{FTA} - \text{OREB} + \text{TOV}$), yielding the home team's raw *Net Rating* per 100 possessions ($\Delta_{HA,t}$).

To prevent uncompetitive late-game bench minutes (*garbage time*) from distorting true team strength, margins are smoothly bounded via a hyperbolic tangent transformation before fitting:

$$\Delta^*_{HA,t} = C \cdot \tanh\left(\frac{\Delta_{HA,t}}{C}\right)$$

### 2. Dynamic Ridge Simple Rating System (SRS)
Latent team strengths $\boldsymbol{\theta} = (\theta_1, \dots, \theta_{30})^\top$ and league-wide home-court advantage $\alpha$ are estimated by solving an exponentially time-weighted Ridge regression:

$$\min_{\boldsymbol{\theta}, \alpha} \sum_{t=1}^{T} e^{-\lambda (T - t)} \left( \Delta^*_{HA,t} - (\theta_H - \theta_A + \alpha) \right)^2 + \gamma \sum_{i=1}^{30} \theta_i^2$$

* **Temporal Decay ($\lambda = 0.035\text{ day}^{-1}$):** Corresponds to a ~19.8-day half-life, allowing the model to adapt quickly to recent form, injuries, and rotation changes.
* **Bayesian Shrinkage ($\gamma = 5.0$):** Anchors small-sample extremes toward the league-average prior ($\theta = 0$).
* **Garbage-Time Cap ($C = 15.0\text{ pts/100 poss}$):** Filters blowout variance while preserving close-game signal.

### 3. Out-of-Sample Walk-Forward Calibration
All hyperparameters $(\lambda, \gamma, C)$ were selected empirically via strict causal walk-forward validation across 302 out-of-sample games (following a 10-day burn-in window), minimizing proper scoring rules:

| Metric | Out-of-Sample Score |
| :--- | :---: |
| **Log-Loss** | `0.6289` |
| **Brier Score** | `0.2193` |

*(Additional structural features such as Back-to-Back fatigue indicators were tested via walk-forward A/B backtesting and excluded under parsimony after showing negligible Log-Loss gain once garbage-time dampening was applied.)*

### 4. Vectorized Monte Carlo & Official NBA Tiebreakers
For each remaining game $k$ on the schedule, home win probability is computed as:

$$p_k = \Phi\left(\frac{\theta_H - \theta_A + \alpha}{\sigma}\right)$$

where $\Phi(\cdot)$ is the standard normal CDF and $\sigma$ is the weighted residual standard deviation. All remaining games are simulated across **$M = 100,000$ iterations** via matrix incidence products.

Whenever a simulation ends in a tie at the 10th-place cutoff within a conference, official NBA tiebreaking rules are evaluated dynamically using combined realized and simulated outcomes:
1. **Head-to-Head** win percentage among tied teams.
2. **Division Leader** status.
3. **Conference** win percentage.

---

## 📊 Daily Tracking & Overnight Movers

The pipeline supports daily snapshots to track single-slate probability shifts across the league:

![2026-27 NBA Postseason Overnight Movers](nba_postseason_movers_20261215.png)

---

## 📂 Repository Structure

```text
nba-postseason-forecast/
├── R/
│   ├── 01_ingest_data.R            # Data extraction via hoopR, abbreviation normalization, and Parquet export
│   ├── 02_model_and_simulate.R     # Weighted Ridge SRS estimation, 100k Monte Carlo engine, and NBA tiebreakers
│   ├── 03_plot_forecast.R          # ggplot2 visualization of P10–P90 win intervals and Top-10 probabilities
│   ├── 04_backtest_hyperparams.R   # Causal walk-forward validation grid search (Log-Loss & Brier Score)
│   └── 05_plot_daily_movers.R      # Captures which teams changed the probability of advancing to the postseason, based on previous day’s results
├── data/
│   └── processed/                  # Clean .parquet artifacts (teams, games, ratings, and forecast summaries)
├── nba_postseason_forecast_20261215.png
├── nba_postseason_movers_20261215.png
└── README.md
```

---

## 🚀 Quickstart

### Prerequisites
Install the required R packages:

```r
install.packages(c("hoopR", "dplyr", "tidyr", "purrr", "arrow", "ggplot2"))
```

### Run the Pipeline
Execute the modular scripts in sequence from the repository root:

```r
# 1. Fetch latest 2026-27 NBA schedule & box scores and save to Parquet
source("R/01_ingest_data.R")

# 2. Estimate calibrated ratings and run 100,000 Monte Carlo simulations
source("R/02_model_and_simulate.R")

# 3. Generate conference forecast visualizations
source("R/03_plot_forecast.R")

# 4. (Optional) Plot overnight probability shifts compared to the previous snapshot
source("R/05_plot_daily_movers.R")
```

---

## 👤 Author

**Maurício Raymundo Belleza**
* GitHub: [@mrbelleza](https://github.com/mrbelleza)
* Related Project: [2027 Formula 1 World Championship Forecast](https://github.com/mrbelleza/f1-world-championship-forecast)