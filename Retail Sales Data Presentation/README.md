# Online Retail SQL Analysis

**Question:** What do cleaned orders from a UK online retailer show about monthly sales, repeat customers and products?

**Answer:** Cleaning changes the story. Once cancellations and exact reversals are removed, the average order is about 39% larger than the raw data suggest (£522 vs £376). Sales climb into the pre-Christmas season, and a small group of repeat customers accounts for most revenue.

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

![Monthly customer retention by first-purchase cohort](figures/cohort_retention_heatmap.png)

Each row is a group of customers who first bought in the same month; each cell is the share of that group who ordered again a given number of months later. Between 15% and 24% of every 2011 cohort ordered in the month after their first purchase. Retention then holds roughly flat instead of decaying, and 9 of the 10 cohorts with more than one month of follow-up reach their highest rate in November 2011 (the diagonal edge of the triangle). The return pattern seems to follow the shopping calendar more than the time since a customer's first order. The December 2010 cohort retains better (32–50%), but it includes established customers whose earlier purchases fall before the data begin, so it is not a fair comparison with later cohorts.

## Three testable actions

1. **Protect high-value repeat relationships.** Review what the 1,311 high-value customers need before designing a retention program; the data show what they buy, not why.
2. **Test a win-back offer for at-risk repeat customers.** The 598 customers in this group generated £673,641 in historical sales. Use a holdout group to measure whether outreach changes behavior.
3. **Investigate products customers reorder.** The cream hanging heart T-light holder (`85123A`) appeared on 1,120 later orders from 407 customers who had bought it before. Check availability and replenishment, without assuming the product causes customers to return.

## Data and method

The workbook has 541,909 transaction lines from December 2010 to December 2011 and appears to be Chen's [UCI Online Retail dataset](https://doi.org/10.24432/C5BW33) (CC BY 4.0). The DuckDB pipeline in [`model.sql`](model.sql) applies the cleaning rules, then builds monthly, cohort, segment, product and country tables. Results are cleaned **gross** sales: unmatched and partial returns are not deducted. Every rule and limitation is documented in [SQL_ANALYSIS.md](SQL_ANALYSIS.md).

Files:

- [`SQL_ANALYSIS.md`](SQL_ANALYSIS.md): cleaning rules, definitions and limitations.
- [`model.sql`](model.sql): DuckDB views. [`run.py`](run.py) and [`extract.py`](extract.py) run the pipeline; [`test_model.py`](test_model.py) tests it in DuckDB and SQLite.
- [`results/`](results/): aggregate CSV exports, including the cohort-by-month grid in [`cohort_retention_matrix.csv`](results/cohort_retention_matrix.csv). [`figures/`](figures/): the charts above; [`plot_cohort_heatmap.py`](plot_cohort_heatmap.py) draws the retention heatmap.
- [`google_data_analytics_capstone_powerpoint.pptx`](google_data_analytics_capstone_powerpoint.pptx): presentation, rebuilt by [`build_presentation.py`](build_presentation.py).
- `R_file_for_capstone.R`: the original Google Data Analytics capstone script, kept for history; it does not produce the current analysis.

## Run

From this folder, with Python 3.10+:

```sh
python -m pip install -r requirements.txt
python run.py "Online Retail.xlsx"
python test_model.py
python build_presentation.py
python plot_cohort_heatmap.py
```

The pipeline writes `outputs/retail.duckdb` and the CSV exports, and will not overwrite an existing output folder (use `--output PATH` for another run).
