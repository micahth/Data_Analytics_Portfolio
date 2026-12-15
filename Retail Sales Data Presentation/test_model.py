"""Portable SQL checks. SQLite is used only as a test oracle, not the project database."""

import csv
import importlib.util
import sqlite3
import sys
import unittest
from pathlib import Path

from run import ROOT, build_model, export, full_month_bounds

SCHEMA = """CREATE TABLE raw_transactions (
 row_id INTEGER, invoice_no TEXT, stock_code TEXT, description TEXT, quantity INTEGER,
 invoice_date TEXT, invoice_minute INTEGER, invoice_month TEXT, unit_price NUMERIC,
 customer_id TEXT, country TEXT)"""


class SQLiteAdapter:
    def __init__(self):
        self.db = sqlite3.connect(":memory:")
        self.db.execute(SCHEMA)

    def execute(self, query, parameters=()):
        if query == (ROOT / "model.sql").read_text(encoding="utf-8"):
            return self.db.executescript(query)
        return self.db.execute(query, parameters)


def line(row, invoice, customer, month, minute, qty, price=1, code="12345",
         country="United Kingdom"):
    return (row, invoice, code, "product", qty, f"{month}-01 00:00:00",
            minute, month, price, customer, country)


class ModelTests(unittest.TestCase):
    def make_adapter(self):
        return SQLiteAdapter()

    def test_partial_boundary_months(self):
        self.assertEqual(full_month_bounds("2020-01-02 00:00:00",
                                          "2020-04-30 23:59:00", 1)[:2],
                         ("2020-02", "2020-03"))
        self.assertEqual(full_month_bounds("2020-01-01 00:00:00",
                                          "2020-02-01 00:00:00", 1)[:2],
                         ("2020-01", "2020-01"))

    def test_reversals_retention_segments_and_full_months(self):
        con = self.make_adapter()
        rows = [
            line(1, "1", "A", "2020-01", 100, 2, 10),
            line(2, "C1", "A", "2020-01", 101, -2, 10),
            line(3, "2", "A", "2020-01", 200, 1, 1000),
            line(4, "3", "A", "2020-02", 50000, 1, 1000),
            line(5, "4", "A", "2020-03", 90000, 1, 1000),
            line(6, "5", "", "2020-03", 90001, 1, 5),
            line(7, "6", "B", "2020-03", 90002, 0, 5),
            line(8, "7", "B", "2020-03", 90003, 1, 0),
        ]
        con.db.executemany("INSERT INTO raw_transactions VALUES (?,?,?,?,?,?,?,?,?,?,?)", rows)
        build_model(con)
        self.assertEqual(con.execute("SELECT COUNT(*) FROM matched_reversals").fetchone()[0], 1)
        self.assertEqual(con.execute("SELECT COUNT(*) FROM orders").fetchone()[0], 4)
        self.assertEqual(con.execute("SELECT COUNT(*) FROM monthly_revenue").fetchone()[0], 2)
        self.assertEqual(con.execute(
            "SELECT customers, returned_later FROM cohort_retention WHERE cohort_month='2020-01'"
        ).fetchone(), (1, 1))
        # 2020-03 is the partial final month, so the matrix stops at month 1.
        self.assertEqual(con.execute(
            "SELECT months_since_first, customers, active_customers, retention_pct "
            "FROM cohort_retention_matrix ORDER BY months_since_first"
        ).fetchall(), [(0, 1, 1, 100.0), (1, 1, 1, 100.0)])
        self.assertEqual(con.execute(
            "SELECT segment FROM customer_segments WHERE customer_id='A'"
        ).fetchone()[0], "High-value repeat")
        self.assertEqual(con.execute(
            "SELECT reorder_orders FROM product_reorders WHERE stock_code='12345'"
        ).fetchone()[0], 2)

    def test_ambiguous_reversals_remain_in_sales(self):
        con = self.make_adapter()
        rows = [line(1, "1", "A", "2020-01", 100, 1),
                line(2, "2", "A", "2020-01", 101, 1),
                line(3, "C1", "A", "2020-01", 102, -1)]
        con.db.executemany("INSERT INTO raw_transactions VALUES (?,?,?,?,?,?,?,?,?,?,?)", rows)
        build_model(con)
        self.assertEqual(con.execute("SELECT COUNT(*) FROM matched_reversals").fetchone()[0], 0)
        self.assertEqual(con.execute("SELECT COUNT(*) FROM orders").fetchone()[0], 2)

    def test_only_exact_known_customer_reversals_within_one_day_match(self):
        con = self.make_adapter()
        rows = [
            line(1, "1", "A", "2020-01", 100, 2, 10),
            line(2, "C1", "A", "2020-01", 1540, -2, 10),
            line(3, "2", "B", "2020-01", 3000, 2, 10),
            line(4, "C2", "B", "2020-01", 4441, -2, 10),
            line(5, "3", "C", "2020-01", 5000, 2, 10),
            line(6, "C3", "C", "2020-01", 5001, -1, 10),
            line(7, "4", "D", "2020-01", 7000, 2, 10),
            line(8, "C4", "D", "2020-01", 7001, -2, 10, code="67890"),
            line(9, "5", "", "2020-01", 9000, 2, 10),
            line(10, "C5", "", "2020-01", 9001, -2, 10),
            line(11, "6", "E", "2020-01", 11000, 2, 10),
            line(12, "C6", "E", "2020-01", 11001, -2, 10, country="France"),
        ]
        con.db.executemany("INSERT INTO raw_transactions VALUES (?,?,?,?,?,?,?,?,?,?,?)", rows)
        build_model(con)
        self.assertEqual(con.execute(
            "SELECT sale_invoice, return_invoice FROM matched_reversals"
        ).fetchall(), [("1", "C1")])
        self.assertEqual(con.execute("SELECT COUNT(*) FROM orders").fetchone()[0], 5)

    def test_country_threshold_and_non_product_codes(self):
        con = self.make_adapter()
        rows = [line(i, str(i), "A", "2020-01", i, 1)
                for i in range(1, 21)]
        rows.append(line(21, "21", "B", "2020-02", 21, 1, code="POST"))
        rows.extend(line(i, str(i), "C", "2020-02", i, 1, country="France")
                    for i in range(22, 41))
        con.db.executemany("INSERT INTO raw_transactions VALUES (?,?,?,?,?,?,?,?,?,?,?)", rows)
        build_model(con)
        self.assertEqual(con.execute("SELECT country, orders FROM country_revenue").fetchall(),
                         [("United Kingdom", 21)])
        self.assertEqual(con.execute("SELECT COUNT(*) FROM products").fetchone()[0], 1)


@unittest.skipUnless(importlib.util.find_spec("duckdb"), "DuckDB is not installed")
class DuckDBModelTests(ModelTests):
    def make_adapter(self):
        import duckdb

        db = duckdb.connect(":memory:")
        db.execute(SCHEMA)
        class Adapter:
            def __init__(self, connection):
                self.db = connection

            def execute(self, query, parameters=()):
                return self.db.execute(query, parameters)

        return Adapter(db)


def audit_real_csv(path):
    con = SQLiteAdapter()
    with open(path, encoding="utf-8", newline="") as source:
        reader = csv.reader(source)
        next(reader)
        con.db.executemany("INSERT INTO raw_transactions VALUES (?,?,?,?,?,?,?,?,?,?,?)", reader)
    build_model(con)
    output = Path(path).parent
    export(con, output)
    for label, query in [
        ("rows", "SELECT COUNT(*) FROM raw_transactions"),
        ("orders", "SELECT COUNT(*) FROM orders"),
        ("reversals", "SELECT COUNT(*) FROM matched_reversals"),
        ("sales", "SELECT ROUND(SUM(revenue), 2) FROM orders"),
        ("known_customer_sales", "SELECT ROUND(SUM(revenue), 2) FROM customer_orders"),
        ("extreme_reversals", """SELECT s.invoice_no, s.revenue, m.return_invoice
            FROM sale_orders_before_reversals s JOIN matched_reversals m
            ON s.invoice_no = m.sale_invoice ORDER BY s.revenue DESC LIMIT 10"""),
    ]:
        print(label, con.execute(query).fetchall())


if __name__ == "__main__":
    if len(sys.argv) == 3 and sys.argv[1] == "--audit-csv":
        audit_real_csv(sys.argv[2])
    else:
        unittest.main()
