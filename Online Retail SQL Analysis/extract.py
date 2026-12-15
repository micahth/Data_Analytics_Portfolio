"""Convert the UCI Excel workbook to a portable, typed CSV."""

import csv
import re
import zipfile
from datetime import datetime, timedelta
from decimal import Decimal
from pathlib import Path
from xml.etree import ElementTree as ET

NS = "{http://schemas.openxmlformats.org/spreadsheetml/2006/main}"
EPOCH = datetime(1899, 12, 30)
FIELDS = (
    "row_id", "invoice_no", "stock_code", "description", "quantity",
    "invoice_date", "invoice_minute", "invoice_month", "unit_price",
    "customer_id", "country",
)


def extract(xlsx, destination):
    with zipfile.ZipFile(xlsx) as workbook:
        with workbook.open("xl/sharedStrings.xml") as source:
            strings = [
                "".join(node.text or "" for node in element.iter(NS + "t"))
                for event, element in ET.iterparse(source, events=("end",))
                if element.tag == NS + "si"
            ]
        with workbook.open("xl/worksheets/sheet1.xml") as source, open(
            destination, "w", encoding="utf-8", newline=""
        ) as output:
            writer = csv.writer(output)
            writer.writerow(FIELDS)
            for _, row in ET.iterparse(source, events=("end",)):
                if row.tag != NS + "row":
                    continue
                cells = {}
                for cell in row.findall(NS + "c"):
                    column = re.match(r"[A-Z]+", cell.attrib["r"]).group()
                    value = cell.find(NS + "v")
                    if value is not None and value.text is not None:
                        cells[column] = (
                            strings[int(value.text)]
                            if cell.get("t") == "s" else value.text
                        )
                if row.get("r") == "1":
                    expected = ["InvoiceNo", "StockCode", "Description", "Quantity",
                                "InvoiceDate", "UnitPrice"]
                    if [cells.get(c) for c in "ABCDEF"] != expected:
                        raise ValueError("Unexpected workbook headers or sheet")
                    customer_column = next(
                        (c for c, v in cells.items() if v == "CustomerID"), None
                    )
                    country_column = next(
                        (c for c, v in cells.items() if v == "Country"), None
                    )
                    if not customer_column or not country_column:
                        raise ValueError("CustomerID or Country column missing")
                else:
                    date = EPOCH + timedelta(days=float(cells["E"]))
                    date = date.replace(second=0, microsecond=0) + timedelta(
                        minutes=1 if date.second >= 30 else 0
                    )
                    price = str(Decimal(cells["F"]).quantize(Decimal("0.0001")))
                    writer.writerow((
                        int(row.get("r")) - 1, cells.get("A", ""), cells.get("B", ""),
                        cells.get("C", ""), cells.get("D", ""), date.isoformat(" "),
                        int((date - EPOCH).total_seconds() // 60), date.strftime("%Y-%m"),
                        price, cells.get(customer_column, ""), cells.get(country_column, ""),
                    ))
                row.clear()


if __name__ == "__main__":
    import argparse

    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("workbook", type=Path)
    parser.add_argument("csv", type=Path)
    args = parser.parse_args()
    extract(args.workbook, args.csv)
