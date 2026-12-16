#!/usr/bin/env python3
"""Fetch monthly FBI CDE agency clearance counts around Flock adoption.

SOURCE / IMPORTANT SCOPE:
    The /summarized/agency/{ORI}/{offense_code} endpoint publishes the FBI's
    monthly UCR Offenses Known and Clearances series. This script fetches
    violent-crime ('V') and property-crime ('P') *clearance COUNTS* and adds
    them. It does NOT count all NIBRS Group A offenses, and the underlying
    summarized data may include SRS as well as NIBRS contributors.

    To avoid misleading labeling, output columns default to
    'index_clearance_...' rather than 'all_clearance_...'. You can request
    --prefix all_clearance for backwards-compatible column names, but the
    values will STILL cover only V + P and MUST NOT be described as all crime.

Input: flock_agency_adoption_dates.csv (ori,adoption_date; 126 agencies)
Output: one row per ORI and adoption date; 24 months before, adoption month,
        24 months after (51 columns), plus a separate audit CSV.

Windows PowerShell:
    python monthly_clearances_fixed.py --self-test
    python monthly_clearances_fixed.py --debug-one CA0380100
    python monthly_clearances_fixed.py

API key: The default CDE host currently needs no key. For the older API host:
    $env:FBI_API_KEY = 'your-key'
    python monthly_clearances_fixed.py --base-url https://api.usa.gov/crime/fbi/cde

Requires: Python 3.9+; standard library only.
"""

import argparse
import csv
import json
import os
import re
import sys
import time
from datetime import date
from pathlib import Path
from urllib.error import HTTPError, URLError
from urllib.parse import quote, urlencode
from urllib.request import Request, urlopen

DEFAULT_BASE = "https://cde.ucr.cjis.gov/LATEST"
LEGACY_BASE = "https://api.usa.gov/crime/fbi/cde"
OFFENSE_CODES = {"V": "violent", "P": "property"}
OFFSETS = range(-24, 25)
MONTH_PATTERN = re.compile(r"^(0?[1-9]|1[0-2])-(\d{4})$")


def parse_month(value):
    if not isinstance(value, str):
        return None
    match = MONTH_PATTERN.fullmatch(value.strip())
    return f"{int(match.group(2)):04d}-{int(match.group(1)):02d}" if match else None


def months_after(adoption, n):
    absolute = adoption.year * 12 + (adoption.month - 1) + n
    return f"{absolute // 12:04d}-{absolute % 12 + 1:02d}"


def from_api_month(iso_month):
    return iso_month[5:7] + "-" + iso_month[:4]


def fields_for(prefix):
    columns = ["ori", "adoption_date"]
    for n in OFFSETS:
        if n < 0:
            columns.append(f"{prefix}_minus_{-n}_months")
        elif n == 0:
            columns.append(f"{prefix}_estimated_treatment_month")
        else:
            columns.append(f"{prefix}_plus_{n}_months")
    return columns


def number(value):
    """Explicit integer counts only, not rates/percentages/strings with decimals."""
    if isinstance(value, bool) or value is None:
        return None
    if isinstance(value, int) and value >= 0:
        return value
    if isinstance(value, str) and re.fullmatch(r"\d+", value.strip()):
        return int(value)
    if isinstance(value, float) and value.is_integer() and value >= 0:
        return int(value)
    return None


def extract_agency_clearance_series(payload):
    """Select *only* offenses.actuals['{AGENCY} Clearances'].

    The FBI response may include 3 levels of rate comparison, e.g.
        offenses.rates['California Clearances']
        offenses.rates['Oakland Police Department Clearances']
    These are NEVER consulted here.

    Returns (agency_label, {YYYY-MM: clearance_count_or_None},
             {YYYY-MM: report_coverage_or_None}).
    """
    if not isinstance(payload, dict):
        raise ValueError("Expected CDE JSON object")
    offenses = payload.get("offenses")
    if not isinstance(offenses, dict):
        raise ValueError("Missing 'offenses' object in FBI response")
    actuals = offenses.get("actuals")
    if not isinstance(actuals, dict):
        raise ValueError("Missing 'offenses.actuals' object in FBI response")

    matches = [(k, v) for k, v in actuals.items()
               if isinstance(k, str) and k.casefold().endswith(" clearances")
               and isinstance(v, dict)]
    if len(matches) != 1:
        raise ValueError("Expected one agency clearance count series under "
                         "offenses.actuals; found: " + repr([k for k, _ in matches]))
    label, raw = matches[0]
    agency_name = label[:-len(" Clearances")]
    series = {}
    for raw_month, raw_value in raw.items():
        month = parse_month(raw_month)
        if month is None:
            continue
        if raw_value is not None and number(raw_value) is None:
            raise ValueError(f"Invalid count value: {label}/{raw_month}={raw_value!r}")
        series[month] = number(raw_value)

    # no report != zero
    participated = payload.get("populations", {}).get("participated_population", {})
    coverage = {}
    if isinstance(participated, dict):
        agency_pop = participated.get(agency_name)
        if isinstance(agency_pop, dict):
            for raw_month, raw_value in agency_pop.items():
                month = parse_month(raw_month)
                if month is not None:
                    coverage[month] = number(raw_value)

    for month in list(series):
        if coverage.get(month, -1) == 0:
            series[month] = None

    return agency_name, series, coverage


def request_cde(base_url, api_key, ori, offense, first_month, last_month, retries=3):
    url = (base_url.rstrip("/") + "/summarized/agency/" + quote(ori) + "/" + offense
           + "?" + urlencode({"type": "counts", "from": from_api_month(first_month),
                              "to": from_api_month(last_month)}))
    headers = {"Accept": "application/json", "User-Agent": "MonthlyClearanceResearch/2.0"}
    if api_key and base_url.rstrip("/") == LEGACY_BASE:
        headers["X-Api-Key"] = api_key
    for attempt in range(retries):
        try:
            req = Request(url, headers=headers)
            with urlopen(req, timeout=45) as response:
                return json.load(response)
        except HTTPError as exc:
            if exc.code not in (429, 500, 502, 503, 504):
                raise RuntimeError(f"HTTP {exc.code} for {offense}") from exc
            err = f"HTTP {exc.code}"
            retry_after = exc.headers.get("Retry-After", "")
            delay = min(int(retry_after), 60) if retry_after.isdigit() else min(2 ** (attempt + 1), 20)
        except (URLError, OSError, TimeoutError, json.JSONDecodeError) as exc:
            err = f"{type(exc).__name__}: {exc}"
            delay = min(2 ** (attempt + 1), 20)
        if attempt < retries - 1:
            time.sleep(delay)
    raise RuntimeError(f"API fetch failed for {ori} {offense}: {err}")


def fetch_with_cache(base, key, ori, offense, first, last, cache_dir, refresh):
    cache_path = cache_dir / f"{ori}_{offense}_{first}_{last}.json" if cache_dir else None
    if cache_path and cache_path.exists() and not refresh:
        with cache_path.open("r", encoding="utf-8") as fh:
            return json.load(fh)
    payload = request_cde(base, key, ori, offense, first, last)
    if cache_path:
        cache_dir.mkdir(parents=True, exist_ok=True)
        tmp = cache_path.with_suffix(".tmp")
        with tmp.open("w", encoding="utf-8") as fh:
            json.dump(payload, fh)
        os.replace(tmp, cache_path)
    return payload


def read_agencies(path):
    with path.open(newline="", encoding="utf-8-sig") as fh:
        reader = csv.DictReader(fh)
        if not {"ori", "adoption_date"}.issubset(reader.fieldnames or []):
            raise ValueError("Input requires 'ori' and 'adoption_date' columns")
        result, seen = [], set()
        for line, entry in enumerate(reader, 2):
            ori = entry["ori"].strip().upper()
            if not re.fullmatch(r"[A-Z]{2}[A-Z0-9]{7}", ori):
                raise ValueError(f"Invalid ORI at line {line}: {ori!r}")
            if ori in seen:
                raise ValueError(f"Duplicate ORI: {ori} at line {line}")
            seen.add(ori)
            result.append((ori, date.fromisoformat(entry["adoption_date"].strip())))
    if not result:
        raise ValueError("Input CSV is empty")
    return result


def write_csv(path, fields, rows):
    path.parent.mkdir(parents=True, exist_ok=True)
    temporary = path.with_suffix(path.suffix + ".tmp")
    with temporary.open("w", newline="", encoding="utf-8-sig") as fh:
        writer = csv.DictWriter(fh, fieldnames=fields, extrasaction="ignore")
        writer.writeheader()
        writer.writerows(rows)
    os.replace(temporary, path)


def join_categories(v, p, adoption):
    """Require both aggregates per month; missing != zero."""
    result = {}
    partial = 0
    for n in OFFSETS:
        month = months_after(adoption, n)
        a, b = v.get(month), p.get(month)
        if a is None or b is None:
            result[n] = ""
            if (a is not None) != (b is not None):
                partial += 1
        else:
            result[n] = a + b
    return result, partial


def self_test():
    """Captured-current-API-shape sample based on the live CDE fixture for Oakland."""
    fixture = {
        "offenses": {
            "rates": {"California Clearances": {"01-2019": 16.12},
                      "Oakland Police Department Clearances": {"01-2019": 24.42}},
            "actuals": {"Oakland Police Department Offenses": {"01-2019": 472},
                        "Oakland Police Department Clearances": {
                            "01-2019": 106, "02-2019": 40, "03-2019": 37}}
        },
        "populations": {"participated_population": {"Oakland Police Department": {
            "01-2019": 434036, "02-2019": 434036, "03-2019": 434036}}}
    }
    name, counts, coverage = extract_agency_clearance_series(fixture)
    assert name == "Oakland Police Department"
    assert counts == {"2019-01": 106, "2019-02": 40, "2019-03": 37}
    assert coverage["2019-01"] == 434036
    fixture["populations"]["participated_population"][name]["02-2019"] = 0
    _, counts, _ = extract_agency_clearance_series(fixture)
    assert counts["2019-02"] is None
    d = date(2023, 8, 15)
    assert months_after(d, -24) == "2021-08"
    assert months_after(d, 24) == "2025-08"
    all_fields = fields_for("index_clearance")
    assert len(all_fields) == 51
    assert all_fields[2] == "index_clearance_minus_24_months"
    assert all_fields[26] == "index_clearance_estimated_treatment_month"
    assert all_fields[-1] == "index_clearance_plus_24_months"
    print("PASS: rates excluded; actual agency counts parsed; missing distinguished from zero; month alignment OK")


def main():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("--input", type=Path, default=Path(__file__).with_name("flock_agency_adoption_dates.csv"))
    p.add_argument("--output", type=Path, default=Path("agency_index_clearances_126.csv"))
    p.add_argument("--base-url", default=DEFAULT_BASE)
    p.add_argument("--prefix", default="index_clearance")
    p.add_argument("--cache-dir", type=Path, default=Path(".fbi_cde_cache"))
    p.add_argument("--no-cache", action="store_true")
    p.add_argument("--refresh", action="store_true", help="Re-download all responses even if cached")
    p.add_argument("--debug-one", metavar="ORI", help="Fetch and display a single ORI's 2 clearance series")
    p.add_argument("--self-test", action="store_true")
    args = p.parse_args()

    if args.self_test:
        self_test()
        return

    if not re.fullmatch(r"[a-z][a-z0-9_]*", args.prefix):
        p.error("--prefix must contain only lowercase letters, digits and underscores")
    api_key = os.environ.get("FBI_API_KEY", "").strip()
    base = args.base_url.rstrip("/")
    if base == LEGACY_BASE and not api_key:
        p.error("The legacy API host requires an FBI_API_KEY environment variable")
    rows = read_agencies(args.input)
    if args.debug_one:
        matches = [entry for entry in rows if entry[0] == args.debug_one.strip().upper()]
        if not matches:
            p.error("--debug-one ORI is not in the input CSV")
        rows = matches

    cache = None if args.no_cache else args.cache_dir
    columns = fields_for(args.prefix)
    audit_cols = ["ori", "adoption_date", "status", "category", "api_source",
                  "violent_agency_name", "property_agency_name", "months_with_counts",
                  "months_positive", "months_zero", "months_missing",
                  "months_partial", "notes_or_error"]
    audit_path = args.output.with_name(args.output.stem + "_audit.csv")
    output_rows, audit_rows = [], []

    print("Source: FBI UCR /summarized/agency API; monthly VIOLENT + PROPERTY clearances.")
    print("WARNING: NOT the all-offense NIBRS total; some agencies may have non-NIBRS UCR reports.")
    if args.prefix == "all_clearance":
        print("WARNING: 'all_clearance' header is a requested alias; its counts still mean V+P only.")

    for i, (ori, adoption) in enumerate(rows, 1):
        first, last = months_after(adoption, -24), months_after(adoption, 24)
        names, series, coverages = {}, {}, {}
        errors = []
        for code in OFFENSE_CODES:
            try:
                payload = fetch_with_cache(base, api_key, ori, code, first, last, cache, args.refresh)
                names[code], series[code], coverages[code] = extract_agency_clearance_series(payload)
            except (RuntimeError, ValueError, HTTPError, KeyError, TypeError) as exc:
                errors.append(f"{code}: {exc}")

        counts = {n: "" for n in OFFSETS}
        partial = 0
        status = "ok"
        notes = ""
        if errors:
            status = "error"
            notes = " | ".join(errors)[:600]
        elif names["V"].casefold() != names["P"].casefold():
            status = "error"
            notes = "Violent and property responses have different agency names"
        else:
            counts, partial = join_categories(series["V"], series["P"], adoption)
            observed = [v for v in counts.values() if v != ""]
            if not observed:
                status = "no_data"
                notes = "No months had both V and P clearance counts"
            elif all(n == 0 for n in observed):
                status = "suspicious_all_zero"
                notes = "Every observed month is zero: check FBI response, agency participation, and coverage"
            elif partial > 0:
                status = "partial_data"
                notes = f"{partial} months have only one category; those combined months are blank"
        record = {"ori": ori, "adoption_date": adoption.isoformat()}
        record.update({column: counts[offset] for offset, column in zip(OFFSETS, columns[2:])})
        output_rows.append(record)
        nonmissing = [n for n in counts.values() if n != ""]
        audit_rows.append({
            "ori": ori, "adoption_date": adoption.isoformat(), "status": status,
            "category": "violent_plus_property_UCR_index_only",
            "api_source": "summarized/agency/{ORI}/{V,P}?type=counts",
            "violent_agency_name": names.get("V", ""),
            "property_agency_name": names.get("P", ""),
            "months_with_counts": len(nonmissing),
            "months_positive": sum(v > 0 for v in nonmissing),
            "months_zero": sum(v == 0 for v in nonmissing),
            "months_missing": 49 - len(nonmissing),
            "months_partial": partial, "notes_or_error": notes,
        })
        print(f"[{i:3}/{len(rows)}] {ori} | {status} | "
              f"{len(nonmissing)} months, {sum(v > 0 for v in nonmissing)} positive", flush=True)

        if args.debug_one:
            for code in OFFENSE_CODES:
                if code in series:
                    positives = [(m, v) for m, v in sorted(series[code].items()) if v is not None and v > 0]
                    print(f"  {code} agency: {names.get(code)} | positive examples: {positives[:10]}")
                    print(f"  {code} reporting population examples: {list(sorted(coverages[code].items()))[:4]}")
            print("  Sample combined counts:", [(months_after(adoption, n), counts[n])
                                                for n in range(-2, 3)])
            break
        if i % 10 == 0 or i == len(rows):
            write_csv(args.output, columns, output_rows)
            write_csv(audit_path, audit_cols, audit_rows)

    if args.debug_one:
        return
    print(f"OUTPUT: {args.output} ({len(output_rows)} agencies x {len(columns)} columns)")
    print(f"AUDIT:  {audit_path}")
    statuses = {}
    for record in audit_rows:
        statuses[record["status"]] = statuses.get(record["status"], 0) + 1
    print("Status counts:", statuses)
    if not any(row["months_positive"] for row in audit_rows):
        print("CRITICAL: No positive clearance counts in ANY agency. "
              "Check sample responses using --debug-one; do not use this dataset.", file=sys.stderr)
        sys.exit(2)


if __name__ == "__main__":
    main()
