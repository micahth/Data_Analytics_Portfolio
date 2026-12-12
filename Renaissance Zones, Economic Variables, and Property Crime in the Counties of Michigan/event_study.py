"""Exploratory cohort-time DID on the archived Stata 117 panel; standard library only."""

import csv
import html
import math
import struct
from pathlib import Path

HERE = Path(__file__).resolve().parent
EARLY_CODING = {"Genesee", "Gratiot", "Houghton", "Ingham"}
OUTCOMES = {"emprat": "Employment ratio", "logrpci": "Log real income per person"}
EVENT_TIMES = range(-5, 6)


def read_panel(path):
    """Read the fixed-width numeric/string records in the supplied Stata 117 file."""
    data = path.read_bytes()

    def section(tag):
        start = data.index(b"<" + tag + b">") + len(tag) + 2
        end = data.index(b"</" + tag + b">", start)
        return data[start:end]

    if section(b"release") != b"117" or section(b"byteorder") != b"LSF":
        raise ValueError("Expected the archived little-endian Stata 117 dataset")
    k = struct.unpack("<H", section(b"K"))[0]
    n = struct.unpack("<I", section(b"N"))[0]
    types = struct.unpack(f"<{k}H", section(b"variable_types"))
    raw_names = section(b"varnames")
    names = [raw_names[i:i + 33].split(b"\0", 1)[0].decode()
             for i in range(0, len(raw_names), 33)]
    if len(names) != k:
        raise ValueError("Unexpected Stata variable names")
    numeric = {65530: "b", 65529: "h", 65528: "i", 65527: "f", 65526: "d"}
    fmt = "<" + "".join(f"{t}s" if 1 <= t <= 2045 else numeric[t] for t in types)
    record = struct.Struct(fmt)
    start = data.index(b"<data>") + len(b"<data>")
    raw = data[start:start + n * record.size]
    if len(raw) != n * record.size or data[start + len(raw):start + len(raw) + 7] != b"</data>":
        raise ValueError("Unexpected Stata data length")
    panel = {}
    for values in record.iter_unpack(raw):
        row = dict(zip(names, values))
        county = row["county"].split(b"\0", 1)[0].decode()
        if not county:
            continue
        year = row["year"]
        if not 1985 <= year <= 2010 or row["renaissancezonegeneral"] not in (0, 1):
            raise ValueError(f"Unexpected year or treatment value: {county}, {year}")
        key = (county, year)
        if key in panel:
            raise ValueError(f"Duplicate county-year: {key}")
        panel[key] = row
    return panel


def treatment_cohorts(panel):
    """Use first recorded positive; correct four pre-effective-year records."""
    first = {}
    for (county, year), row in panel.items():
        if row["renaissancezonegeneral"] == 1:
            first[county] = min(first.get(county, year), year)
    early = {county for county, year in first.items() if year == 1996}
    if early != EARLY_CODING or any(year < 1996 for year in first.values()):
        raise ValueError(f"Unexpected pre-1997 treatment flags: {early}")
    return {county: max(year, 1997) for county, year in first.items()}


def earlier_timing_scenario(cohorts):
    """Illustrate sensitivity to both military-site counties starting in 1997."""
    expected = {"Iosco": 1998, "Macomb": 2001}
    if any(cohorts.get(county) != year for county, year in expected.items()):
        raise ValueError("Unexpected archived timing for military-site counties")
    return {county: 1997 if county in expected else year for county, year in cohorts.items()}


def estimate(panel, cohorts, outcome, event_times=EVENT_TIMES):
    """Unadjusted group-time DID with never-treated controls and a universal base."""
    counties = sorted({county for county, _ in panel})
    controls = [county for county in counties if county not in cohorts]
    groups = sorted(set(cohorts.values()))

    def change(county, base, year):
        before, after = panel.get((county, base)), panel.get((county, year))
        if before is None or after is None:
            return None
        x, y = before[outcome], after[outcome]
        # Stata's float missing values start at 0x7f000000.
        if not math.isfinite(x) or not math.isfinite(y) or x >= 1.7e38 or y >= 1.7e38:
            return None
        return y - x

    results = []
    for event_time in event_times:
        cells = []
        for group in groups:
            base, year = group - 1, group + event_time
            treated = [change(c, base, year) for c in counties if cohorts.get(c) == group]
            untreated = [change(c, base, year) for c in controls]
            treated = [v for v in treated if v is not None]
            untreated = [v for v in untreated if v is not None]
            if not treated or not untreated:
                raise ValueError(f"No paired observations for {outcome}, cohort {group}, year {year}")
            att = sum(treated) / len(treated) - sum(untreated) / len(untreated)
            cells.append((group, len(treated), len(untreated), att))
        total = sum(cell[1] for cell in cells)
        results.append({
            "outcome": outcome, "event_time": event_time,
            "estimate": sum(n * att for _, n, _, att in cells) / total,
            "treated_counties": total,
            "control_counties_min": min(n for _, _, n, _ in cells),
            "cohorts": len(cells),
        })
    return results


def sensitivity(panel, cohorts, outcome):
    """Compare timing scenarios and leave-one-treated-county-out estimates."""
    original = estimate(panel, cohorts, outcome)
    alternative = estimate(panel, earlier_timing_scenario(cohorts), outcome)
    exclusions = {}
    for county in sorted(cohorts):
        subset = {key: value for key, value in panel.items() if key[0] != county}
        remaining = {name: year for name, year in cohorts.items() if name != county}
        exclusions[county] = estimate(subset, remaining, outcome)

    rows = []
    for i, (base, alternate) in enumerate(zip(original, alternative)):
        values = [(estimates[i]["estimate"], county) for county, estimates in exclusions.items()]
        low, low_county = min(values)
        high, high_county = max(values)
        rows.append({
            "outcome": outcome, "event_time": base["event_time"],
            "archived_flag_timing": base["estimate"],
            "all_1997_assumption": alternate["estimate"],
            "leave_one_out_min": low, "min_excluded_county": low_county,
            "leave_one_out_max": high, "max_excluded_county": high_county,
        })
    return rows


def write_csv(path, rows):
    with path.open("w", newline="", encoding="utf-8") as file:
        writer = csv.DictWriter(file, fieldnames=rows[0].keys(), lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)


def write_plot(path, results):
    width, height = 840, 620
    left, right = 95, 800
    parts = [
        f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" height="{height}" viewBox="0 0 {width} {height}" role="img" aria-labelledby="title desc">',
        '<title id="title">Exploratory event study: archived flag timing</title>',
        '<desc id="desc">Cohort-weighted differences in county changes relative to never-treated counties, with year minus one as the reference. No confidence intervals are shown.</desc>',
        '<rect width="100%" height="100%" fill="white"/>',
        '<g font-family="sans-serif" fill="#172b3a">',
        '<text x="95" y="34" font-size="21" font-weight="bold">Archived flag timing: exploratory event study</text>',
        '<text x="95" y="55" font-size="13">Never-treated county comparison; reference year = -1; no confidence intervals</text>',
    ]
    for index, (outcome, title) in enumerate(OUTCOMES.items()):
        rows = [r for r in results if r["outcome"] == outcome]
        top, bottom = 105 + index * 240, 260 + index * 240
        bound = max(abs(r["estimate"]) for r in rows) * 1.2 or 1
        x = lambda event: left + (event + 5) / 10 * (right - left)
        y = lambda value: (top + bottom) / 2 - value / bound * (bottom - top) / 2
        parts.extend([
            f'<text x="{left}" y="{top - 20}" font-size="15" font-weight="bold">{html.escape(title)}</text>',
            f'<line x1="{left}" y1="{y(0):.2f}" x2="{right}" y2="{y(0):.2f}" stroke="#777"/>',
            f'<line x1="{x(-0.5):.2f}" y1="{top}" x2="{x(-0.5):.2f}" y2="{bottom}" stroke="#aaa" stroke-dasharray="4 4"/>',
            f'<text x="{left - 10}" y="{top + 4}" font-size="11" text-anchor="end">{bound:.3f}</text>',
            f'<text x="{left - 10}" y="{y(0) + 4:.2f}" font-size="11" text-anchor="end">0</text>',
            f'<text x="{left - 10}" y="{bottom + 4}" font-size="11" text-anchor="end">{-bound:.3f}</text>',
        ])
        points = " ".join(f'{x(r["event_time"]):.2f},{y(r["estimate"]):.2f}' for r in rows)
        parts.append(f'<polyline points="{points}" fill="none" stroke="#146b80" stroke-width="2"/>')
        for row in rows:
            cx, cy = x(row["event_time"]), y(row["estimate"])
            parts.append(f'<circle cx="{cx:.2f}" cy="{cy:.2f}" r="4" fill="#146b80"/>')
            parts.append(f'<text x="{cx:.2f}" y="{bottom + 19}" font-size="11" text-anchor="middle">{row["event_time"]}</text>')
    parts.extend([
        '<text x="448" y="550" font-size="13" text-anchor="middle">Years relative to assumed first exposure</text>',
        '<text x="95" y="582" font-size="12">County-level estimates; small cohorts and treatment timing require caution.</text>',
        '</g></svg>',
    ])
    path.write_text("\n".join(parts) + "\n", encoding="utf-8")


def main():
    panel = read_panel(HERE / "HolmquistData.dta")
    cohorts = treatment_cohorts(panel)
    results = [row for outcome in OUTCOMES for row in estimate(panel, cohorts, outcome)]
    write_csv(HERE / "event_study_results.csv", results)
    write_csv(HERE / "event_study_cohorts.csv",
              [{"county": county,
                "first_positive_flag": min(y for (c, y), row in panel.items()
                                           if c == county and row["renaissancezonegeneral"] == 1),
                "analysis_cohort": year}
               for county, year in sorted(cohorts.items())])
    write_csv(HERE / "event_study_sensitivity.csv",
              [row for outcome in OUTCOMES for row in sensitivity(panel, cohorts, outcome)])
    write_plot(HERE / "event_study.svg", results)
    print(f"{len(cohorts)} treated counties; {len({c for c, _ in panel}) - len(cohorts)} comparison counties")
    for row in results:
        print(f'{row["outcome"]:8s} {row["event_time"]:3d}: {row["estimate"]: .5f} '
              f'(treated={row["treated_counties"]}, controls>={row["control_counties_min"]})')


if __name__ == "__main__":
    main()
