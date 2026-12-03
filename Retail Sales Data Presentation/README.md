# Online retail SQL analysis

What do cleaned sales show about monthly revenue, repeat customers and products?
The [analysis](SQL_ANALYSIS.md) documents the DuckDB queries, data-quality rules,
limitations and three evidence-led recommendations. The corrected presentation is
`google_data_analytics_capstone_powerpoint.pptx`; `results/` contains aggregate
CSV exports. The older `R_file_for_capstone.R` is historical and does not produce
the current analysis.

The source workbook contains 541,909 rows from December 2010 to December 2011
and appears to be Chen's [UCI Online Retail dataset](https://doi.org/10.24432/C5BW33)
(CC BY 4.0), although it has not been compared against a fresh UCI download.
It remains committed at approximately 24 MB. Sales are gross, not net: partial
and unmatched returns are not deducted. See the analysis for all cleaning rules.

## Run

From this directory with Python 3.10+:

```sh
python -m pip install -r requirements.txt
python run.py "Online Retail.xlsx"
python test_model.py
python build_presentation.py
```

The pipeline creates `outputs/retail.duckdb` and CSV exports; it refuses to
overwrite an existing output directory. Choose a new directory with
`--output PATH` for another run. A Tableau Public or Power BI dashboard has not
yet been built.
