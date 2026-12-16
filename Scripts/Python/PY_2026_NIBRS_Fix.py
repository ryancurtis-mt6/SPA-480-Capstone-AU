#!/usr/bin/env python3
"""Add 2026 YTD NIBRS clearance months to an existing output CSV.

Uses the existing nibrs_true_monthly_clearances.py parser, scans ONLY the
2026 NIBRS Year-to-Date master ZIP, and preserves every pre-2026 CSV cell.

Place beside nibrs_true_monthly_clearances.py and your prior output CSV.
Download the FBI CDE 2026 NIBRS Year-to-Date Master File, save it as
nibrs_master/nibrs-2026.zip, then run:

    py update_nibrs_2026_only.py

Results: nibrs_true_monthly_clearances_126_with_2026.csv and audit files.
No third-party dependencies. Existing CSV remains unchanged.
"""
from __future__ import annotations

import argparse
import collections
import csv
import datetime as dt
from pathlib import Path

import nibrs_true_monthly_clearances as n


def load_csv(path: Path):
    if not path.is_file():
        raise FileNotFoundError(f"Missing {path}. Keep prior output in this folder or pass --existing.")
    with path.open("r", newline="", encoding="utf-8-sig") as f:
        reader = csv.DictReader(f)
        return list(reader.fieldnames or []), list(reader)


def update(existing: Path, master: Path, output: Path, unit: str):
    if existing.resolve() == output.resolve():
        raise ValueError("Output must differ from existing file to protect previous results.")
    if not master.is_file():
        raise FileNotFoundError(
            f"Cannot find {master}. Download '2026' from FBI CDE > Documents & Downloads > "
            "Year-to-Date Master Files > NIBRS, and save it as nibrs-2026.zip in the nibrs_master folder."
        )
    fields, rows = load_csv(existing)
    if not rows or not set(n.FIELDS).issubset(fields):
        raise ValueError("The existing CSV is empty or lacks required 49-month clearance columns.")

    agencies = []
    seen = set()
    for row in rows:
        ori = row['ori'].strip().upper()
        if ori in seen:
            raise ValueError(f"Duplicate ORI in existing CSV: {ori}")
        seen.add(ori)
        agencies.append((ori, dt.date.fromisoformat(row['adoption_date'].strip())))
    results = {ori: n.Results() for ori, _ in agencies}

    print(f"Processing ONLY the 2026 NIBRS YTD master: {master}", flush=True)
    stats = n.parse_year(master, 2026, set(results), results, unit=unit)
    if not any(2026 in result.agency_headers for result in results.values()):
        raise ValueError(
            "No target-agency NIBRS batch headers were found in this file. "
            "Check that it is the *NIBRS* 2026 Year-to-Date Master ZIP, "
            "not a 2026 report/table or another collection. Nothing was overwritten."
        )

    month_audit = []
    states = collections.Counter()
    changed = 0
    for row, (ori, adoption) in zip(rows, agencies):
        result = results[ori]
        for offset in n.OFFSETS:
            month = n.iso_month(adoption, offset)
            if not month.startswith("2026-"):
                continue
            count = result.totals.get(month, 0)
            unknown = result.unknown.get(month, [])
            if unknown:
                status, value, comment = "unknown_offense_count", "", " | ".join(sorted(set(unknown)))
            elif 2026 not in result.agency_headers:
                status, value, comment = "agency_not_in_master", "", "No NIBRS BH agency header"
            elif month in result.observed:
                status, value, comment = "observed", count, ""
            elif count > 0:
                status, value, comment = ("clearance_without_monthly_reporting_flag", count,
                                          "Check NIBRS batch-header reporting flag")
            else:
                status, value, comment = "not_reporting", "", "No NIBRS monthly reporting flag"
            row[n.column(offset)] = value
            changed += 1
            states[status] += 1
            month_audit.append({
                "ori": ori, "adoption_date": adoption.isoformat(),
                "relative_month": offset, "calendar_month": month,
                "status": status, "clearance_count": value,
                "known_clearances": count, "reporting_flag": int(month in result.observed),
                "master_file": str(master), "comments": comment,
            })
    if not changed:
        raise ValueError("Existing adoption windows contain no 2026 months. Nothing was written.")

    n.csv_write(output, fields, rows)

    old_audit = existing.with_name(existing.stem + "_audit.csv")
    new_audit = output.with_name(output.stem + "_audit.csv")
    if old_audit.exists():
        old_fields, audit_rows = load_csv(old_audit)
        new_2026 = {(r['ori'], r['calendar_month']): r for r in month_audit}
        merged = []
        for r in audit_rows:
            key = (r.get('ori', ''), r.get('calendar_month', ''))
            if key in new_2026:
                merged.append(new_2026.pop(key))
            else:
                merged.append(r)
        merged.extend(new_2026.values())
        n.csv_write(new_audit, old_fields, merged)
    else:
        n.csv_write(new_audit, n.AUDIT_FIELDS, month_audit)

    old_sources = existing.with_name(existing.stem + "_sources.csv")
    new_sources = output.with_name(output.stem + "_sources.csv")
    source = dict(year=2026, path=str(master), status="ok",
                  matched_agencies=stats.get('matched_agencies', 0),
                  admin_records=stats.get('admin_records', 0),
                  arrest_records=stats.get('arrest_records', 0),
                  window_records=stats.get('window_records', 0), error="")
    if old_sources.exists():
        old_fields, source_rows = load_csv(old_sources)
        source_rows = [r for r in source_rows if str(r.get('year')) != '2026'] + [source]
        n.csv_write(new_sources, old_fields, source_rows)
    else:
        n.csv_write(new_sources, n.SOURCE_FIELDS, [source])

    print(f"DONE: {output} ({len(rows)} agencies, {changed} 2026 cells updated)")
    print(f"Matched agency headers: {len([r for r in results.values() if 2026 in r.agency_headers])}")
    print("2026 statuses:", ", ".join(f"{k}={v}" for k, v in sorted(states.items())))
    print(f"Audit: {new_audit}\nSources: {new_sources}")
    print(f"Preserved all existing pre-2026 values; original CSV unchanged: {existing}")


def main():
    base = Path(__file__).resolve().parent
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--existing", type=Path, default=base / "nibrs_true_monthly_clearances_126.csv")
    parser.add_argument("--master", type=Path, default=base / "nibrs_master" / "nibrs-2026.zip")
    parser.add_argument("--output", type=Path, default=base / "nibrs_true_monthly_clearances_126_with_2026.csv")
    parser.add_argument("--unit", choices=("offenses", "incidents"), default="offenses")
    args = parser.parse_args()
    update(args.existing, args.master, args.output, args.unit)


if __name__ == '__main__':
    main()
