"""Build a DuckDB database and dashboard-ready aggregates from the source XLSX."""

import argparse
import csv
import tempfile
from datetime import datetime
from pathlib import Path

from extract import extract

ROOT = Path(__file__).resolve().parent
EXPORTS = {
    "monthly_revenue": "SELECT * FROM monthly_revenue ORDER BY month",
    "cohort_retention": "SELECT * FROM cohort_retention ORDER BY cohort_month",
    "cohort_retention_matrix": """SELECT * FROM cohort_retention_matrix
                                  ORDER BY cohort_month, months_since_first""",
    "customer_segments": "SELECT * FROM segment_summary ORDER BY revenue_gbp DESC, segment",
    "top_products": """SELECT p.*, COALESCE(r.reorder_orders, 0) AS reorder_orders,
                              COALESCE(r.reorder_customers, 0) AS reorder_customers,
                              COALESCE(r.reorder_revenue_gbp, 0) AS reorder_revenue_gbp
                       FROM products p LEFT JOIN product_reorders r USING (stock_code)
                       ORDER BY p.revenue_gbp DESC, p.stock_code""",
    "country_revenue": "SELECT * FROM country_revenue ORDER BY revenue_gbp DESC, country",
    "matched_reversals": "SELECT * FROM matched_reversals ORDER BY sale_invoice",
}


def full_month_bounds(first_date, last_date, last_minute):
    first = datetime.fromisoformat(first_date)
    last = datetime.fromisoformat(last_date)
    first_index = first.year * 12 + first.month - 1 + (first.day != 1)
    # The last observed month is always excluded: its end is not observed.
    last_index = last.year * 12 + last.month - 2
    month = lambda index: f"{index // 12:04d}-{index % 12 + 1:02d}"
    return month(first_index), month(last_index), last_minute


def build_model(con):
    first, last, minute = con.execute(
        "SELECT MIN(invoice_date), MAX(invoice_date), MAX(invoice_minute) FROM raw_transactions"
    ).fetchone()
    if not first or not last:
        raise ValueError("The input contains no dated rows")
    con.execute("CREATE TABLE dataset_bounds "
                "(first_full_month VARCHAR, last_full_month VARCHAR, last_minute BIGINT)")
    con.execute("INSERT INTO dataset_bounds VALUES (?, ?, ?)",
                full_month_bounds(first, last, minute))
    conflicts = con.execute("""
        SELECT COUNT(*) FROM (
          SELECT invoice_no FROM raw_transactions
          WHERE invoice_no <> '' AND UPPER(SUBSTR(invoice_no, 1, 1)) <> 'C'
            AND quantity > 0 AND unit_price > 0
          GROUP BY invoice_no
          HAVING MIN(customer_id) <> MAX(customer_id) OR MIN(country) <> MAX(country)
             OR MIN(invoice_month) <> MAX(invoice_month)
        ) conflicts
    """).fetchone()[0]
    if conflicts:
        raise ValueError(f"{conflicts} sale invoices have inconsistent customer, country or month")
    con.execute((ROOT / "model.sql").read_text(encoding="utf-8"))


def export(con, output):
    for name, query in EXPORTS.items():
        result = con.execute(query)
        with (output / f"{name}.csv").open("w", encoding="utf-8", newline="") as f:
            writer = csv.writer(f, lineterminator="\n")
            writer.writerow([column[0] for column in result.description])
            while rows := result.fetchmany(10000):
                writer.writerows(rows)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("workbook", type=Path, help="UCI Online Retail.xlsx")
    parser.add_argument("--output", type=Path, default=ROOT / "outputs",
                        help="new output directory (must not already exist)")
    args = parser.parse_args()
    import duckdb

    args.output.mkdir(parents=True, exist_ok=False)
    with tempfile.TemporaryDirectory() as temp:
        csv_path = Path(temp) / "raw.csv"
        extract(args.workbook, csv_path)
        con = duckdb.connect(str(args.output / "retail.duckdb"))
        try:
            con.execute("""
                CREATE TABLE raw_transactions AS SELECT * FROM read_csv(
                  ?, header=true, null_padding=false, allow_quoted_nulls=false,
                  columns={'row_id':'BIGINT', 'invoice_no':'VARCHAR', 'stock_code':'VARCHAR',
                  'description':'VARCHAR', 'quantity':'INTEGER', 'invoice_date':'VARCHAR',
                  'invoice_minute':'BIGINT', 'invoice_month':'VARCHAR',
                  'unit_price':'DECIMAL(18,4)', 'customer_id':'VARCHAR', 'country':'VARCHAR'},
                  nullstr='__NO_NULLS__')
            """, [str(csv_path)])
            build_model(con)
            export(con, args.output)
            print(f"Built {args.output / 'retail.duckdb'} and {len(EXPORTS)} CSV exports")
        finally:
            con.close()


if __name__ == "__main__":
    main()
