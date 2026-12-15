# Data Analytics Portfolio

Micah Holmquist: data analysis with **SQL, Python, R and Stata**.

## Featured projects

| Project | What it shows | Tools |
|---|---|---|
| [ICE arrests and detention, 2023–2026](https://github.com/micahth/ice-data) | Reproducible pipeline over 650,000+ records: cleaning, trend analysis, survival analysis, regression with uncertainty, forecasting backtests in which no model beat last month's value, automated tests | Python, pandas, statsmodels, Streamlit, GitHub Actions |
| [Medicare claims cost and utilization](https://github.com/micahth/claims-cost-utilization) | Health-plan metrics (PMPM, high-cost members, 30-day readmissions, chronic-condition cost), a high-cost member model with about 11 times the base-rate hit rate, and an HTML dashboard generated from the query results | DuckDB SQL, Python, scikit-learn |
| [Bank account application fraud](Bank%20Account%20Application%20Fraud/README.md) | Cost-sensitive classification with a time-based split, results at the real-world fraud rate, the BAF benchmark metric and an age fairness audit | R (LightGBM, random forest, logistic regression, KNN, decision tree) |

## More projects in this repository

| Project | Question | Tools |
|---|---|---|
| [Online retail SQL analysis](Online%20Retail%20SQL%20Analysis/README.md) | What do cleaned orders show about sales and repeat customers, and can a churn model beat the RFM rule? | DuckDB SQL, Python, scikit-learn |
| [Renaissance Zones](Renaissance%20Zones%2C%20Economic%20Variables%2C%20and%20Property%20Crime%20in%20the%20Counties%20of%20Michigan/README.md) | Are Michigan tax-incentive zones linked to employment and income, and those to property crime? (2017 thesis, reproduced in Python, with a wild cluster bootstrap and synthetic controls) | Stata, Python |
| [NFL win-loss](Win-Loss%20Percentage%20in%20the%20NFL%20Understanding%20Variables%20Within%20the%20NFL/README.md) | Which team statistics are associated with win percentage, and can they predict next season? (group class project, revised) | R (lasso, ridge) |

Each project README gives the question, answer, data source and instructions to reproduce the results.

## Running the R projects

1. Install R (4.x) and the packages listed in each project README.
2. Set the working directory to the project folder (the scripts use relative paths).
3. `source()` the script. Outputs go to an `outputs/` folder, which is git-ignored.

## Data and licensing

The MIT license in this repository covers the **code**. Datasets are third-party or course-supplied and keep their own terms; each project README lists its source.
