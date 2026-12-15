"""Rebuild the PowerPoint from the verified DuckDB database and CSV exports."""

import csv
import re
import tempfile
import zipfile
from pathlib import Path
from xml.etree import ElementTree as ET

import duckdb

ROOT = Path(__file__).resolve().parent
DECK = ROOT / "google_data_analytics_capstone_powerpoint.pptx"
DATABASE = ROOT / "outputs" / "retail.duckdb"
EMU = 914400
P = "http://schemas.openxmlformats.org/presentationml/2006/main"
A = "http://schemas.openxmlformats.org/drawingml/2006/main"
R = "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
REL = "http://schemas.openxmlformats.org/package/2006/relationships"
ET.register_namespace("p", P)
ET.register_namespace("a", A)
ET.register_namespace("r", R)
ET.register_namespace("", REL)

NAVY = "15324B"
TEAL = "0A8F88"
MINT = "DDF4EE"
ORANGE = "E69B42"
INK = "203242"
MUTED = "627485"
PALE = "F4F7FA"
WHITE = "FFFFFF"
GRID = "D9E1E8"


def q(ns, name):
    return f"{{{ns}}}{name}"


def read_csv(name):
    with (ROOT / "outputs" / name).open(encoding="utf-8", newline="") as f:
        return list(csv.DictReader(f))


def add_shape(tree, shape_id, name, x, y, w, h, text=None, size=12, color=INK,
              bold=False, fill=None, align="l", valign="ctr", rounded=False,
              margin=0.06):
    sp = ET.SubElement(tree, q(P, "sp"))
    nv = ET.SubElement(sp, q(P, "nvSpPr"))
    ET.SubElement(nv, q(P, "cNvPr"), {"id": str(shape_id), "name": name})
    ET.SubElement(nv, q(P, "cNvSpPr"), {"txBox": "1"})
    ET.SubElement(nv, q(P, "nvPr"))
    sppr = ET.SubElement(sp, q(P, "spPr"))
    xfrm = ET.SubElement(sppr, q(A, "xfrm"))
    ET.SubElement(xfrm, q(A, "off"), {"x": str(round(x * EMU)), "y": str(round(y * EMU))})
    ET.SubElement(xfrm, q(A, "ext"), {"cx": str(round(w * EMU)), "cy": str(round(h * EMU))})
    geom = ET.SubElement(sppr, q(A, "prstGeom"), {"prst": "roundRect" if rounded else "rect"})
    ET.SubElement(geom, q(A, "avLst"))
    if fill:
        solid = ET.SubElement(sppr, q(A, "solidFill"))
        ET.SubElement(solid, q(A, "srgbClr"), {"val": fill})
    else:
        ET.SubElement(sppr, q(A, "noFill"))
    line = ET.SubElement(sppr, q(A, "ln"))
    ET.SubElement(line, q(A, "noFill"))
    tx = ET.SubElement(sp, q(P, "txBody"))
    ET.SubElement(tx, q(A, "bodyPr"), {
        "wrap": "square", "lIns": str(round(margin * EMU)),
        "rIns": str(round(margin * EMU)), "tIns": str(round(margin * EMU)),
        "bIns": str(round(margin * EMU)), "anchor": valign,
    })
    ET.SubElement(tx, q(A, "lstStyle"))
    for line_text in (text or "").split("\n"):
        para = ET.SubElement(tx, q(A, "p"))
        ET.SubElement(para, q(A, "pPr"), {"algn": align})
        if line_text:
            run = ET.SubElement(para, q(A, "r"))
            props = ET.SubElement(run, q(A, "rPr"), {
                "lang": "en-GB", "sz": str(round(size * 100)),
                **({"b": "1"} if bold else {}),
            })
            solid = ET.SubElement(props, q(A, "solidFill"))
            ET.SubElement(solid, q(A, "srgbClr"), {"val": color})
            ET.SubElement(props, q(A, "latin"), {"typeface": "Aptos"})
            t = ET.SubElement(run, q(A, "t"))
            t.text = line_text
        ET.SubElement(para, q(A, "endParaRPr"), {"lang": "en-GB"})


class Slide:
    def __init__(self, number, title, deck_title="ONLINE RETAIL | CLEANED SALES, CUSTOMERS & PRODUCTS"):
        self.root = ET.Element(q(P, "sld"), {"showMasterSp": "0"})
        c = ET.SubElement(self.root, q(P, "cSld"))
        bg = ET.SubElement(c, q(P, "bg"))
        bgpr = ET.SubElement(bg, q(P, "bgPr"))
        solid = ET.SubElement(bgpr, q(A, "solidFill"))
        ET.SubElement(solid, q(A, "srgbClr"), {"val": PALE})
        tree = ET.SubElement(c, q(P, "spTree"))
        group = ET.SubElement(tree, q(P, "nvGrpSpPr"))
        ET.SubElement(group, q(P, "cNvPr"), {"id": "1", "name": ""})
        ET.SubElement(group, q(P, "cNvGrpSpPr"))
        ET.SubElement(group, q(P, "nvGrpSpPr"))
        grppr = ET.SubElement(tree, q(P, "grpSpPr"))
        xfrm = ET.SubElement(grppr, q(A, "xfrm"))
        for node, attrs in [
            ("off", {"x": "0", "y": "0"}), ("ext", {"cx": "0", "cy": "0"}),
            ("chOff", {"x": "0", "y": "0"}), ("chExt", {"cx": "0", "cy": "0"}),
        ]:
            ET.SubElement(xfrm, q(A, node), attrs)
        self.tree = tree
        self.next_id = 2
        self.number = number
        self.add("header", 0.55, 0.28, 12.2, 0.24, deck_title, 8, TEAL, True)
        self.add("title", 0.55, 0.60, 12.2, 0.54, title, 25, NAVY, True)
        self.add("rule", 0.55, 1.22, 12.2, 0.025, "", fill=TEAL)
        self.add("footer", 0.55, 7.12, 12.2, 0.18,
                 f"Chen (2015), UCI Online Retail, doi:10.24432/C5BW33 | 1 Dec 2010–9 Dec 2011 | {number:02d}",
                 8, MUTED)
        ET.SubElement(self.root, q(P, "clrMapOvr"))
        self.root[-1].append(ET.Element(q(A, "masterClrMapping")))

    def add(self, name, x, y, w, h, text, size=12, color=INK, bold=False,
            fill=None, align="l", valign="ctr", rounded=False, margin=0.06):
        add_shape(self.tree, self.next_id, name, x, y, w, h, text, size, color,
                  bold, fill, align, valign, rounded, margin)
        self.next_id += 1

    def card(self, x, y, w, label, value, note="", accent=TEAL):
        self.add("card", x, y, w, 1.2, "", fill=WHITE, rounded=True)
        self.add("card accent", x, y, 0.07, 1.2, "", fill=accent)
        self.add("card label", x + 0.18, y + 0.12, w - 0.32, 0.24, label.upper(),
                 9, MUTED, True)
        self.add("card value", x + 0.18, y + 0.37, w - 0.32, 0.43, value,
                 23, NAVY, True)
        if note:
            self.add("card note", x + 0.18, y + 0.84, w - 0.32, 0.24, note, 9, MUTED)

    def horizontal_bars(self, rows, x, y, label_w, bar_w, row_h, max_value,
                        value_key, label_key, formatter, highlight=None):
        for i, row in enumerate(rows):
            yy = y + i * row_h
            value = float(row[value_key])
            self.add("chart label", x, yy, label_w, row_h * 0.8, str(row[label_key]),
                     9, INK, False)
            width = max(0.025, bar_w * value / max_value)
            color = ORANGE if highlight and row[label_key] == highlight else TEAL
            self.add("bar", x + label_w, yy + row_h * 0.12, width,
                     row_h * 0.55, "", fill=color)
            self.add("bar value", x + label_w + width + 0.06, yy,
                     max(0.8, bar_w * 0.4), row_h * 0.8, formatter(row),
                     8.5, MUTED)

    def xml(self):
        return ET.tostring(self.root, encoding="utf-8", xml_declaration=True)


def make_slides(con):
    all_stats = con.execute("""
        WITH invoice AS (
            SELECT invoice_no, SUM(quantity * unit_price) AS amount
            FROM raw_transactions GROUP BY invoice_no
        )
        SELECT COUNT(*),
               COUNT(*) FILTER (WHERE UPPER(LEFT(invoice_no, 1)) = 'C'),
               COUNT(*) FILTER (WHERE UPPER(LEFT(invoice_no, 1)) <> 'C'),
               AVG(amount), MEDIAN(amount)
        FROM invoice
    """).fetchone()
    sales_stats = con.execute("""
        WITH invoice AS (
            SELECT invoice_no, SUM(quantity * unit_price) AS amount
            FROM raw_transactions
            WHERE UPPER(LEFT(invoice_no, 1)) <> 'C' AND quantity > 0 AND unit_price > 0
            GROUP BY invoice_no
        )
        SELECT COUNT(*), AVG(amount), MEDIAN(amount) FROM invoice
    """).fetchone()
    final_stats = con.execute(
        "SELECT COUNT(*), AVG(revenue), MEDIAN(revenue) FROM orders"
    ).fetchone()
    cancelled_revenue = con.execute("""
        SELECT -SUM(quantity * unit_price) FROM raw_transactions
        WHERE UPPER(LEFT(invoice_no, 1)) = 'C'
    """).fetchone()[0]
    reversals = con.execute("SELECT COUNT(*) FROM matched_reversals").fetchone()[0]
    monthly = read_csv("monthly_revenue.csv")
    cohorts = read_csv("cohort_retention_90d.csv")
    churn = {r["method"].split(":")[0].split(",")[0]: r for r in read_csv("churn_model_metrics.csv")}
    churn_segments = {r["segment"]: r for r in read_csv("churn_model_by_rfm_segment.csv")}
    segments = read_csv("customer_segments.csv")
    countries = read_csv("country_revenue.csv")[:8]
    products_result = con.execute("""
        SELECT p.stock_code, p.example_description, p.revenue_gbp,
               COALESCE(r.reorder_orders, 0) AS reorder_orders,
               COALESCE(r.reorder_customers, 0) AS reorder_customers
        FROM products p LEFT JOIN product_reorders r USING (stock_code)
        ORDER BY reorder_orders DESC, p.stock_code LIMIT 8
    """)
    product_columns = [column[0] for column in products_result.description]
    products = [dict(zip(product_columns, row)) for row in products_result.fetchall()]
    special_countries = con.execute("""
        SELECT country, COUNT(*) AS orders FROM orders
        WHERE country IN ('Austria','Cyprus','Poland','Switzerland')
        GROUP BY country ORDER BY country
    """).fetchall()
    country_orders = dict(special_countries)
    fmt_money = lambda n: f"£{float(n):,.0f}"

    slides = []
    cover = Slide(1, "")
    background = cover.root.find(f"./{q(P, 'cSld')}/{q(P, 'bg')}/{q(P, 'bgPr')}/{q(A, 'solidFill')}/{q(A, 'srgbClr')}")
    background.set("val", NAVY)
    for shape in list(cover.tree)[2:]:
        cover.tree.remove(shape)
    cover.add("cover kicker", 0.9, 0.8, 11.4, 0.35, "RETAIL TRANSACTION ANALYSIS  /  2010–11",
              12, "69D6C7", True)
    cover.add("cover title", 0.9, 1.75, 11.1, 1.45,
              "What the orders\nactually show", 38, WHITE, True)
    cover.add("cover accent", 0.9, 3.48, 1.0, 0.08, "", fill=ORANGE)
    cover.add("cover subtitle", 0.9, 3.95, 10.8, 0.86,
              "A cleaned SQL analysis of revenue, repeat customers and products",
              20, WHITE)
    cover.add("cover dataset", 0.9, 5.85, 10.8, 0.65,
              "541,909 source rows  •  Full-month comparisons  •  Cancellations and exact reversals excluded",
              11, "D4DFE8")
    cover.add("cover author", 0.9, 6.85, 10.8, 0.25, "MICAH HOLMQUIST  |  DATA ANALYTICS PORTFOLIO",
              9, "AFC1CF", True)
    slides.append(cover)

    s = Slide(2, "Removing cancellations changes the order story")
    s.add("intro", 0.65, 1.38, 12, 0.42,
          "The old £376 mean and £208 median treated cancellation invoices as orders.",
          14, INK)
    s.card(0.65, 2.0, 3.85, "Invoice IDs in workbook", f"{all_stats[0]:,}",
           f"{all_stats[1]:,} cancellation invoices", TEAL)
    s.card(4.75, 2.0, 3.85, "Sales invoices", f"{sales_stats[0]:,}",
           "positive quantities/prices; no C-prefixed IDs", ORANGE)
    s.card(8.85, 2.0, 3.85, "Full exact reversals removed", f"{reversals:,}",
           "sale invoices uniquely matched within 24 hours", TEAL)
    s.add("stats table title", 0.72, 3.55, 11.9, 0.35,
          "TYPICAL INVOICE VALUE (GBP)", 11, MUTED, True)
    s.add("stats labels", 0.75, 4.0, 3.7, 0.55,
          "All invoice IDs\n(excludes no cancellations)", 12, MUTED)
    s.add("stats values all", 5.0, 4.0, 6.5, 0.55,
          f"Mean £{all_stats[3]:,.2f}     Median £{all_stats[4]:,.2f}", 19, NAVY, True)
    s.add("stats labels sale", 0.75, 4.75, 3.7, 0.55,
          "Sales invoices\n(excludes C invoices)", 12, MUTED)
    s.add("stats values sale", 5.0, 4.75, 6.5, 0.55,
          f"Mean £{sales_stats[1]:,.2f}     Median £{sales_stats[2]:,.2f}",
          19, TEAL, True)
    s.add("final stats", 0.75, 5.55, 11.6, 0.45,
          f"After removing {reversals} confirmed full reversals: {final_stats[0]:,} invoices · "
          f"mean £{final_stats[1]:,.2f} · median £{final_stats[2]:,.2f}",
          12, INK, True, fill=MINT, rounded=True)
    s.add("caveat", 0.75, 6.18, 11.6, 0.45,
          f"Cancellation invoices total £{cancelled_revenue:,.0f} in negative line value. "
          "Unmatched or partial returns may still affect gross sales.", 10, MUTED)
    slides.append(s)

    dec = next(r for r in monthly if r["month"] == "2010-12")
    nov = next(r for r in monthly if r["month"] == "2011-11")
    growth = (float(nov["revenue_gbp"]) / float(dec["revenue_gbp"]) - 1) * 100
    s = Slide(3, "Monthly gross sales: use full months, not false certainty")
    s.add("monthly intro", 0.68, 1.38, 11.9, 0.4,
          f"Cleaned gross revenue: December 2010 to November 2011 is +{growth:.0f}%, "
          "but the months are not seasonally comparable.", 13, INK)
    months = monthly
    s.horizontal_bars(months, 0.8, 1.95, 1.0, 5.4, 0.38,
                      max(float(r["revenue_gbp"]) for r in months),
                      "revenue_gbp", "month", lambda r: fmt_money(r["revenue_gbp"]))
    s.add("monthly annotation", 9.5, 2.0, 3.0, 1.0,
          f"DEC 2010\n{fmt_money(dec['revenue_gbp'])}", 17, NAVY, True)
    s.add("monthly annotation two", 9.5, 3.35, 3.0, 1.0,
          f"NOV 2011\n{fmt_money(nov['revenue_gbp'])}", 17, TEAL, True)
    s.add("monthly caveat", 9.5, 4.85, 3.05, 1.15,
          "November is pre-Christmas peak. December 2011 has only 9 days, so it is excluded. No year-over-year seasonal claim.", 11, MUTED, False, fill=WHITE, rounded=True)
    s.add("monthly measure", 0.8, 6.65, 11.4, 0.3,
          "Revenue only (£); monthly order counts are available in the SQL export. Cancellation invoices and 70 matched reversals excluded.",
          9, MUTED)
    slides.append(s)

    s = Slide(4, "Country results: compare scale, not noisy growth rates")
    s.add("country intro", 0.68, 1.38, 11.9, 0.48,
          "Revenue for the full observation period; countries require at least 20 cleaned orders.",
          13, INK)
    s.horizontal_bars(countries, 0.8, 2.0, 1.7, 5.2, 0.5,
                      max(float(r["revenue_gbp"]) for r in countries),
                      "revenue_gbp", "country", lambda r: fmt_money(r["revenue_gbp"]))
    small_text = ", ".join(
        f"{name} ({country_orders.get(name, 0)} orders)"
        for name in ("Austria", "Cyprus", "Poland")
    )
    sw = next(r for r in read_csv("country_revenue.csv") if r["country"] == "Switzerland")
    s.add("small country note", 10.15, 2.05, 2.35, 1.65,
          f"Below the reporting threshold:\n{small_text}", 11, MUTED, False, fill=WHITE, rounded=True)
    s.add("switzerland note", 10.15, 4.05, 2.35, 0.95,
          f"Switzerland\n{int(sw['orders'])} orders · {fmt_money(sw['revenue_gbp'])}",
          11, NAVY, True, fill=MINT, rounded=True)
    s.add("country caveat", 0.8, 6.45, 11.5, 0.55,
          "No country-growth ranking: the old December 2010 vs November 2011 comparison mixes holiday periods, and the named small markets have too few orders for stable rates.",
          10, MUTED)
    slides.append(s)

    s = Slide(5, "Repeat customers: 90-day return rate by first month")
    s.add("cohort intro", 0.68, 1.38, 11.9, 0.48,
          "Share of known-ID customers who ordered again 1–90 days after their first observed order.",
          13, INK)
    s.horizontal_bars(cohorts, 1.0, 1.98, 1.2, 7.0, 0.42,
                      100, "returned_90d_pct", "cohort_month",
                      lambda r: f"{float(r['returned_90d_pct']):.1f}%  "
                                f"({int(r['returned_90d']):,}/{int(r['customers']):,})")
    s.add("cohort definition", 0.8, 6.02, 11.5, 0.25,
          "Every customer gets the same 90-day window, so cohorts are comparable. Cohorts from September 2011 on lack 90 days of follow-up and are left out.",
          9, MUTED)
    s.add("cohort caution", 0.8, 6.32, 11.5, 0.5,
          "December 2010 includes long-standing customers whose first order predates the data, which likely inflates its rate. Customer analyses use known IDs only (406,829 of 541,909 rows; about 75%).",
          9, MUTED)
    slides.append(s)

    s = Slide(6, "Segments focus attention on observed repeat behavior")
    s.add("rfm intro", 0.68, 1.38, 11.9, 0.48,
          "Rule-based RFM groups use recency, invoice frequency and cleaned gross spend—not statistical clusters.",
          13, INK)
    segs = segments
    total_rev = max(float(r["revenue_gbp"]) for r in segs)
    s.horizontal_bars(segs, 0.85, 2.05, 2.1, 5.3, 0.69, total_rev,
                      "revenue_gbp", "segment", lambda r: fmt_money(r["revenue_gbp"]))
    for i, r in enumerate(segs):
        yy = 2.05 + i * 0.69
        s.add("segment customers", 10.45, yy, 2.2, 0.42,
              f"{int(r['customers']):,} customers · {fmt_money(r['revenue_per_customer_gbp'])}/customer",
              9, MUTED)
    s.add("segment definitions", 0.85, 5.95, 11.45, 0.8,
          "High-value repeat: ≤90 days, 3+ invoices, £1,000+ spend. Active repeat: ≤90 days and 2+ invoices. At-risk repeat: >90 days and 2+ invoices. One-order groups split at 90 days.",
          10, MUTED, False, fill=WHITE, rounded=True)
    s.add("segment warning", 0.85, 6.82, 11.45, 0.22,
          "Historical dataset ends in 2011; “at risk” is a retrospective segment, not a current-customer label.",
          9, MUTED)
    slides.append(s)

    rule, logit, gbm = churn["RFM rule"], churn["Logistic regression"], churn["Gradient boosting"]
    s = Slide(7, "Predicting who lapses: a model against the RFM rule")
    s.add("churn intro", 0.68, 1.38, 11.9, 0.48,
          f"Who will not order in the 90 days after {rule['test_snapshot'][:10]}? Trained on an earlier snapshot; "
          f"{float(rule['churn_rate']):.0%} of {int(rule['customers']):,} customers lapsed.",
          13, INK)
    for i, (label, row, accent) in enumerate([
        ("RFM rule: 90+ days since last order", rule, MUTED),
        ("Logistic regression", logit, TEAL),
        ("Gradient boosting", gbm, TEAL),
    ]):
        s.card(0.8 + i * 3.95, 2.05, 3.7, label, f"{float(row['precision']):.0%} precision",
               f"ROC AUC {float(row['roc_auc']):.2f} · {int(row['flagged']):,} flagged", accent)
    one_order = churn_segments["Recent one-order"]
    gain = 100 * (float(logit["precision"]) - float(rule["precision"]))
    s.add("churn takeaway", 0.8, 3.65, 11.5, 1.1,
          f"The rule cannot flag recent one-order customers, yet {float(one_order['churn_rate']):.0%} of them lapsed. "
          f"At the same number of flags, the gradient boosting model picks {int(one_order['model_flagged']):,} of them, "
          f"and logistic regression's precision is {gain:.1f} points higher than the rule's.",
          12, NAVY, True, fill=MINT, rounded=True)
    s.add("churn method", 0.8, 5.0, 11.5, 0.9,
          "Features: recency, frequency, spend, tenure, average order, last-90-day activity, gap between orders, distinct products and UK flag, all from orders before the snapshot. "
          "Both models are compared with the rule at the same number of flagged customers.",
          10, MUTED)
    s.add("churn caution", 0.8, 6.05, 11.5, 0.6,
          "One test window in 2011, so the gain is modest and unproven over time. A score says who is likely to lapse, not whether outreach would change it; that needs a holdout test.",
          9, MUTED)
    slides.append(s)

    s = Slide(8, "Products with the most observed repeat orders")
    s.add("product intro", 0.68, 1.38, 11.9, 0.48,
          "Later purchase of the same stock code by the same identified customer.",
          13, INK)
    s.horizontal_bars(products, 0.85, 2.0, 1.15, 5.6, 0.51,
                      max(int(r["reorder_orders"]) for r in products),
                      "reorder_orders", "stock_code", lambda r: f"{int(r['reorder_orders']):,} later orders")
    for i, r in enumerate(products):
        yy = 2.0 + i * 0.51
        s.add("product customers", 10.15, yy, 2.1, 0.38,
              f"{int(r['reorder_customers']):,} customers", 8.5, MUTED)
    p = next(r for r in products if r["stock_code"] == "85123A")
    s.add("product takeaway", 0.85, 6.45, 11.5, 0.52,
          f"85123A: {int(p['reorder_orders']):,} later same-item orders from "
          f"{int(p['reorder_customers']):,} customers. Repeat association suggests an availability test—not a causal claim.",
          11, NAVY, True, fill=MINT, rounded=True)
    slides.append(s)

    s = Slide(9, "Three testable actions—no unsupported marketing claims")
    actions = [
        ("1", "Protect high-value repeat relationships",
         "1,311 customers generated £6.77m in observed known-customer gross sales. Interview and test service/availability improvements with a holdout."),
        ("2", "Test a measured win-back, targeted by the model",
         "598 historical at-risk repeat customers generated £674k. Target by lapse score rather than the 90-day rule, randomize outreach and compare incremental orders against a no-contact group."),
        ("3", "Test availability for repeat products",
         f"85123A had {int(p['reorder_orders']):,} later same-item orders. Monitor stock-outs and repeat orders; measure lift before scaling."),
    ]
    for i, (n, heading, body) in enumerate(actions):
        y = 1.65 + i * 1.45
        s.add("action card", 0.75, y, 11.8, 1.15, "", fill=WHITE, rounded=True)
        s.add("action number", 0.95, y + 0.16, 0.5, 0.55, n, 22, TEAL, True)
        s.add("action heading", 1.55, y + 0.12, 10.5, 0.3, heading, 15, NAVY, True)
        s.add("action detail", 1.55, y + 0.48, 10.5, 0.52, body, 11, INK)
    s.add("limits", 0.8, 6.25, 11.55, 0.75,
          "Limits: 2010–11 data only; no marketing, web-change or cost data; customer IDs missing on about 25% of rows; unmatched/partial returns may remain. These data describe associations, not causes.",
          10, MUTED, False, fill=MINT, rounded=True)
    slides.append(s)
    return [s.xml() for s in slides]


def rewrite_deck(slide_xml):
    if not DATABASE.exists():
        raise FileNotFoundError(f"Run the DuckDB pipeline first: {DATABASE}")
    con = duckdb.connect(str(DATABASE), read_only=True)
    try:
        slides = make_slides(con)
    finally:
        con.close()

    with zipfile.ZipFile(DECK, "r") as src:
        files = {name: src.read(name) for name in src.namelist()}
    pres = ET.fromstring(files["ppt/presentation.xml"])
    listing = pres.find(q(P, "sldIdLst"))
    for child in list(listing):
        listing.remove(child)
    for i in range(len(slides)):
        ET.SubElement(listing, q(P, "sldId"), {
            "id": str(256 + i), q(R, "id"): f"rId{i + 2}",
        })
        files[f"ppt/slides/slide{i + 1}.xml"] = slides[i]
        rels = ET.Element(q(REL, "Relationships"))
        ET.SubElement(rels, q(REL, "Relationship"), {
            "Id": "rId1",
            "Type": "http://schemas.openxmlformats.org/officeDocument/2006/relationships/slideLayout",
            "Target": "../slideLayouts/slideLayout2.xml",
        })
        files[f"ppt/slides/_rels/slide{i + 1}.xml.rels"] = ET.tostring(
            rels, encoding="utf-8", xml_declaration=True
        )
    files["ppt/presentation.xml"] = ET.tostring(pres, encoding="utf-8", xml_declaration=True)

    rels = ET.fromstring(files["ppt/_rels/presentation.xml.rels"])
    for relationship in list(rels):
        if relationship.get("Type", "").endswith("/slide"):
            target = relationship.get("Target", "")
            match = re.fullmatch(r"slides/slide(\d+)\.xml", target)
            if match and int(match.group(1)) > len(slides):
                rels.remove(relationship)
    existing = {relationship.get("Id"): relationship for relationship in rels}
    for i in range(len(slides)):
        if f"rId{i + 2}" in existing:
            if existing[f"rId{i + 2}"].get("Target") != f"slides/slide{i + 1}.xml":
                raise ValueError(f"rId{i + 2} is already used for something other than slide {i + 1}")
        else:
            ET.SubElement(rels, q(REL, "Relationship"), {
                "Id": f"rId{i + 2}",
                "Type": "http://schemas.openxmlformats.org/officeDocument/2006/relationships/slide",
                "Target": f"slides/slide{i + 1}.xml",
            })
    files["ppt/_rels/presentation.xml.rels"] = ET.tostring(
        rels, encoding="utf-8", xml_declaration=True
    )

    content = ET.fromstring(files["[Content_Types].xml"])
    for override in list(content):
        match = re.fullmatch(r"/ppt/slides/slide(\d+)\.xml", override.get("PartName", ""))
        if match and int(match.group(1)) > len(slides):
            content.remove(override)
    parts = {override.get("PartName") for override in content}
    CT = "http://schemas.openxmlformats.org/package/2006/content-types"
    for i in range(len(slides)):
        if f"/ppt/slides/slide{i + 1}.xml" not in parts:
            ET.SubElement(content, f"{{{CT}}}Override", {
                "PartName": f"/ppt/slides/slide{i + 1}.xml",
                "ContentType": "application/vnd.openxmlformats-officedocument.presentationml.slide+xml",
            })
    # PowerPoint and LibreOffice expect [Content_Types].xml in the default
    # namespace (no ns0: prefixes), so map it to "" just for this file.
    ET.register_namespace("", CT)
    files["[Content_Types].xml"] = ET.tostring(content, encoding="utf-8", xml_declaration=True)
    ET.register_namespace("", REL)

    with tempfile.NamedTemporaryFile(dir=DECK.parent, suffix=".pptx", delete=False) as tmp:
        tmp_path = Path(tmp.name)
    try:
        with zipfile.ZipFile(tmp_path, "w", zipfile.ZIP_DEFLATED) as dst:
            for name, payload in files.items():
                match = re.fullmatch(r"ppt/slides/slide(\d+)\.xml", name)
                if match and int(match.group(1)) > len(slides):
                    continue
                if name.startswith("ppt/slides/_rels/slide"):
                    match = re.search(r"slide(\d+)\.xml\.rels$", name)
                    if match and int(match.group(1)) > len(slides):
                        continue
                dst.writestr(name, payload)
        tmp_path.replace(DECK)
    finally:
        tmp_path.unlink(missing_ok=True)


if __name__ == "__main__":
    rewrite_deck(make_slides)
