# Online Retail SQL Analysis

**Questions:** What do cleaned orders from a UK online retailer show about monthly sales, repeat customers and products? And can a model predict which customers will lapse better than the usual RFM rule?

**Answer:** Cleaning changes the story. Once cancellations and exact reversals are removed, the average order is about 39% larger than the raw data suggest (£522 vs £376). Sales climb into the pre-Christmas season, and a small group of repeat customers accounts for most revenue. A churn model beats the "no order in 90 days" rule, but only modestly (62% against 59% precision), and mostly by catching recent one-order customers the rule cannot flag.

## Why the cleaning matters

| Order definition | Invoices | Mean order | Median order |
|---|---:|---:|---:|
| Raw: every invoice ID, including cancellations | 25,900 | £376.36 | £207.54 |
| Sale invoices only (no `C` cancellations, positive quantity and price) | 19,960 | £534.40 | £303.84 |
| **Cleaned: also removing 70 matched full reversals** | **19,890** | **£521.65** | **£303.86** |

The raw figures treat 3,836 cancellation invoices as orders. The reversal rule removes a sale only when it is uniquely matched to a complete cancellation for the same customer within 24 hours; the 70 pairs are listed in [`results/matched_reversals.csv`](results/matched_reversals.csv).

## Results

![Monthly cleaned gross sales](figures/monthly_sales.png)

Cleaned gross sales rise from about £0.5–0.8m a month in early 2011 to £1.50m in November 2011. December 2010 and November 2011 are not seasonally comparable, so the 83% difference between them is not year-over-year growth.

![Sales by customer segment](figures/customer_segments.png)

1,311 high-value repeat customers generate £6.77m of the £8.62m in sales to identifiable customers.

## Retention over a fixed window

| First-order month | Customers | Ordered again within 90 days |
|---|---:|---:|
| Dec 2010 | 885 | 57.7% |
| Jan 2011 | 416 | 46.6% |
| Feb 2011 | 380 | 42.9% |
| Mar 2011 | 452 | 38.5% |
| Apr 2011 | 300 | 39.0% |
| May 2011 | 284 | 33.1% |
| Jun 2011 | 242 | 35.5% |
| Jul 2011 | 187 | 40.1% |
| Aug 2011 | 169 | 44.4% |

Each customer gets the same 90 days after their first order, so the cohorts can be compared, unlike the older "returned in any later month" measure (kept in [`results/cohort_retention.csv`](results/cohort_retention.csv)), which gives early cohorts up to a year to return. Cohorts from September 2011 on don't have 90 days of follow-up and are left out. December 2010 likely overstates retention, since it includes long-standing customers whose real first order predates the data. Among the rest, retention dips in late spring and rises again for the cohorts that reached the pre-Christmas season inside their window.

## Predicting who lapses

[`churn_model.py`](churn_model.py) predicts which customers will not order in the next 90 days. Features come only from orders before a snapshot date; the model is trained on a June 2011 snapshot and tested on September 2011. The baseline is the RFM rule's definition of lapsed: no order in the last 90 days.

| Method (1,469 of 3,368 customers flagged) | Precision | Recall | ROC AUC |
|---|---:|---:|---:|
| RFM rule: no order in the last 90 days | 58.7% | 59.5% | 0.683 |
| Logistic regression | 62.4% | 63.3% | 0.741 |
| Gradient boosting | 62.4% | 63.2% | 0.734 |

The gain is real but modest, and the simpler logistic regression does as well as gradient boosting. The more useful finding is who gets flagged: the rule can never flag a recent one-order customer, yet 55% of them lapsed, and the model picks out 269 of those 412. Results by segment are in [`results/churn_model_by_rfm_segment.csv`](results/churn_model_by_rfm_segment.csv). This is a single test window in 2011, and a lapse score says who is likely to leave, not whether contacting them would change anything.

## Three testable actions

1. **Protect high-value repeat relationships.** Review what the 1,311 high-value customers need before designing a retention program; the data show what they buy, not why.
2. **Test a win-back offer, targeted by the churn model.** The 598 at-risk repeat customers generated £673,641 in historical sales. Target by lapse score rather than the 90-day rule alone, and use a holdout group to measure whether outreach changes behavior.
3. **Investigate products customers reorder.** The cream hanging heart T-light holder (`85123A`) appeared on 1,120 later orders from 407 customers who had bought it before. Check availability and replenishment, without assuming the product causes customers to return.

## Data and method

The workbook has 541,909 transaction lines from December 2010 to December 2011 and appears to be Chen's [UCI Online Retail dataset](https://doi.org/10.24432/C5BW33) (CC BY 4.0). The DuckDB pipeline in [`model.sql`](model.sql) applies the cleaning rules, then builds monthly, cohort, segment, product and country tables. Results are cleaned **gross** sales: unmatched and partial returns are not deducted. Every rule and limitation is documented in [SQL_ANALYSIS.md](SQL_ANALYSIS.md).

Files:

- [`SQL_ANALYSIS.md`](SQL_ANALYSIS.md): cleaning rules, definitions and limitations.
- [`model.sql`](model.sql): DuckDB views. [`run.py`](run.py) and [`extract.py`](extract.py) run the pipeline; [`test_model.py`](test_model.py) tests it in DuckDB and SQLite.
- [`churn_model.py`](churn_model.py): the churn model, compared with the RFM rule.
- [`results/`](results/): aggregate CSV exports. [`figures/`](figures/): the charts above.
- [`google_data_analytics_capstone_powerpoint.pptx`](google_data_analytics_capstone_powerpoint.pptx): presentation, rebuilt by [`build_presentation.py`](build_presentation.py).
- [`archive/R_file_for_capstone.R`](archive/R_file_for_capstone.R): the original Google Data Analytics capstone script, kept for history; it does not produce the current analysis.

## Run

From this folder, with Python 3.10+:

```sh
python -m pip install -r requirements.txt
python run.py "Online Retail.xlsx"
python churn_model.py outputs/retail.duckdb
python test_model.py
python build_presentation.py
```

The pipeline writes `outputs/retail.duckdb` and the CSV exports (the churn model adds its tables to the same folder), and will not overwrite an existing output folder (use `--output PATH` for another run).
