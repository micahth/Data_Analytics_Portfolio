# Retail SQL analysis

**Status:** The DuckDB pipeline has been run on the repository workbook. The
old presentation and R script should not be used as evidence for this
analysis. The tables in `results/` are the DuckDB exports.

## Reproduce

The starting workbook is the repository's `Online Retail.xlsx`, with 541,909
rows. It appears to be the [UCI Online Retail dataset](https://doi.org/10.24432/C5BW33)
(Chen, D., 2015; [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)),
but its identity against the UCI download has not been verified. The added
`TotalPrice` column is ignored. The source workbook remains in the repository
until the replacement can be verified.

From this directory, with Python 3.10+ and DuckDB installed:

```sh
python -m pip install -r requirements.txt
python run.py "Online Retail.xlsx"
python test_model.py
python build_presentation.py
```

The pipeline creates `outputs/retail.duckdb` and six aggregate CSVs; use
`--output PATH` for a new output directory. It will not overwrite an existing
directory. `model.sql` contains the analysis views. `extract.py` checks the
first sheet's headers and converts Excel prices to four decimal places.
`build_presentation.py` regenerates the replacement PowerPoint from the database
and CSV exports in the default `outputs/` directory. Tests exercise the model in DuckDB when installed, as well as in
SQLite.

## Rules and limitations

- The workbook has 25,900 distinct invoice IDs, including 3,836 `C`-prefixed
  cancellation invoices. Across all invoice IDs, mean invoice value is £376.36
  and median is £207.54. Excluding cancellation invoices and requiring positive
  quantities/prices leaves 19,960 sale invoices (mean £534.40; median £303.84).
  Removing 70 uniquely matched full reversals leaves 19,890 invoices (mean
  £521.65; median £303.86). These definitions distinguish the cancellation
  correction from the additional exact-reversal rule.
- Sales lines must have invoice, stock code, country and date, a positive
  quantity and price, and an invoice number not starting with `C`. Revenue
  is quantity times price. Counts in the raw workbook: 9,288 `C` rows,
  10,624 negative-quantity rows and 2,517 nonpositive-price rows; categories
  overlap.
- Remove a positive invoice if it is uniquely matched to a complete `C`
  invoice for the same known customer and country within 24 hours, with the
  same stock codes, prices and quantities. Matches must be unique in both
  directions. The audit identifies 70 pairs, including `581483`/`C581484`
  (£168,469.60) and `541431`/`C541433` (£77,183.60). The pair list is in
  `results/matched_reversals.csv`.
- Other cancellation rows are excluded, but unmatched and partial returns are
  not deducted. Results are cleaned **gross sales**, not net revenue;
  anonymous, ambiguous and delayed reversals can still inflate them. The
  24-hour match is a conservative heuristic, not proof. Duplicate-looking
  lines are retained because their validity cannot be established.
- An invoice is an order. The pipeline rejects conflicting customer IDs,
  countries or months within a sale invoice; it uses the earliest timestamp
  when line times differ. Postage and other positive non-product lines remain
  in total revenue. Product rankings use codes 5–8 characters long beginning
  with five digits; this heuristic may omit some merchandise.
- The first month is used only if observation starts on its first day; the
  last observed month is always excluded. The monthly table covers December
  2010 through November 2011, not the partial December 2011. Comparing the
  endpoints gives 83% higher cleaned gross sales in November than December, but
  these months are not seasonally comparable (November is pre-Christmas). It is
  not same-month year-over-year growth.
- Customer analyses require an ID; the 135,080 raw rows without one remain
  eligible for sales totals. Cohorts start at the first **observed** purchase;
  returning means any purchase in a later calendar month. Later cohorts have
  shorter follow-up and the final month is partial, so rates are not directly
  comparable.
- RFM uses the last observed transaction as its reference, invoice count for
  frequency and cleaned gross spend for monetary value. In priority order:
  high-value repeat = ≤90 days, ≥3 orders, ≥£1,000; active repeat = ≤90 days
  and ≥2 orders; at-risk repeat = >90 days and ≥2 orders; recent one-order =
  ≤90 days; otherwise inactive one-order. These are descriptive choices, not
  validated predictions or current customer status.
- A product reorder is a later invoice containing the same stock code bought
  by the same known customer. Equal timestamps are ordered by invoice number.
  It does not show that the product caused a customer to return. Country
  totals require at least 20 cleaned orders; this does not remove wholesale
  concentration or seasonality.

## Three evidence-led actions

The figures are retrospective DuckDB results, not current forecasts.

1. **Protect high-value repeat relationships.** The 1,311 customers in this
   segment generated £6.77m of £8.62m in known-customer gross sales. Review
   their needs before testing a retention program; the data do not show why
   they buy.
2. **Test a win-back for at-risk repeat customers.** The 598 customers in this
   group generated £673,641 in historical gross sales. Use a holdout group to
   measure whether outreach changes future behavior.
3. **Investigate repeat-demand products.** Stock code `85123A` (cream hanging
   heart T-light holder) appeared on 1,120 later orders from 407 customers who
   had previously bought the item. Consider availability and replenishment
   tests, without claiming the item caused retention.

`results/` provides monthly, cohort, segment, product and country aggregates
`results/` provides monthly, cohort, segment, product and country aggregates
for charting. Do not mix pounds and units on one axis; display
the gross-sales and partial-period limitations alongside the charts.
