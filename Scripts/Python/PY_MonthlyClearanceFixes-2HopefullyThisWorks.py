#!/usr/bin/env python3
"""
Monthly NIBRS Group A cleared OFFENSE counts for the agencies in an ORI/adoption CSV.

Reads the FBI's actual yearly NIBRS MASTER files (fixed-width Group A segments),
NOT the /summarized API and NOT the broken /nibrs/agency/all API response.

A clearance is one Group A incident cleared by first arrest (segment 06) or
exceptional means (segment 01). We count its constituent NIBRS offenses:
  * persons: once per victim x offense code (segment 04)
  * property and society: once per offense (segment 02), with a motor-vehicle
    theft adjustment based on vehicles reported stolen (segment 03)
  * 09C (justifiable homicide) and 09D (suicide) are NOT counted as crimes.
Clearances are assigned to the month of the first arrest / exceptional-clearance
DATE, NOT to the month the crime occurred.

A time-window record (W1/W6) may contain a clearance but not the victim counts
needed to compute an exact Group A OFFENSE total. It is counted only if all
its offense types are property/society offenses other than motor vehicle theft;
otherwise months affected by it are BLANK, not underestimated. Use --unit
incidents for an incident-clearance alternative that includes window events.

Input:  ori,adoption_date       (126 agencies; one per row)
Output: ori,adoption_date,all_clearance_minus_24_months,...,
        all_clearance_estimated_treatment_month,...,
        all_clearance_plus_24_months
Also writes a row-per-agency-per-month audit CSV and a source-file audit CSV.

Installation (Windows):
    No third-party Python packages required.
    For ZIPs using older Deflate64 compression: winget install 7zip.7zip

Run (automatic FBI CDE master-file downloads, where available):
    py nibrs_true_monthly_clearances.py --download

Or download the yearly NIBRS MASTER ZIP files yourself from FBI CDE and place
in a folder called nibrs_master/, named e.g. nibrs-2022.zip:
    py nibrs_true_monthly_clearances.py --masters nibrs_master

Self-test (no network or dependencies):
    py nibrs_true_monthly_clearances.py --self-test

Source: FBI CDE -> Documents & Downloads -> Master File Downloads -> NIBRS.
The FBI API key is not used because this information cannot be reliably obtained
from the public agency /nibrs/agency/.../all monthly endpoint.
"""

from __future__ import annotations

import argparse
import collections
import contextlib
import csv
import http.client
import io
import json
import datetime as dt
import os
import shutil
import struct
import subprocess
import time
import urllib.error
import urllib.parse
import urllib.request
import zipfile
import re
import sys
import tempfile
from dataclasses import dataclass, field
from pathlib import Path

MONTHS = ("jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sep", "oct", "nov", "dec")
PERSON = frozenset(("09A", "09B", "09C", "100", "11A", "11B", "11C", "11D", "13A", "13B", "13C", "36A", "36B", "64A", "64B"))
NOT_CRIMES = frozenset(("09C", "09D"))
CLEAR_CODES = frozenset("ABCDE")
OFFSETS = range(-24, 25)


def column(n: int, prefix="all_clearance") -> str:
    if n < 0:
        return f"{prefix}_minus_{-n}_months"
    if n > 0:
        return f"{prefix}_plus_{n}_months"
    return f"{prefix}_estimated_treatment_month"


FIELDS = ["ori", "adoption_date"] + [column(i) for i in OFFSETS]
AUDIT_FIELDS = ["ori", "adoption_date", "relative_month", "calendar_month", "status",
                "clearance_count", "known_clearances", "reporting_flag",
                "master_file", "comments"]
SOURCE_FIELDS = ["year", "path", "status", "matched_agencies", "admin_records",
                 "arrest_records", "window_records", "error"]


def iso_month(d: dt.date, n: int) -> str:
    months = d.year * 12 + d.month - 1 + n
    return f"{months // 12:04d}-{months % 12 + 1:02d}"


def compact_date(s: bytes) -> str | None:
    try:
        value = s.strip().decode("ascii")
        if not re.fullmatch(r"(?:19|20)\d{6}", value):
            return None
        return dt.date(int(value[:4]), int(value[4:6]), int(value[6:8])).isoformat()
    except ValueError:
        return None


def yyyymm(s: bytes) -> str | None:
    v = compact_date(s)
    return v[:7] if v else None


def value(s: bytes) -> str:
    return s.decode("ascii", "replace").strip()


def integer(s: bytes, default: int | None = None) -> int | None:
    s = s.strip()
    return int(s) if s.isdigit() else default


def read_agencies(path: Path) -> list[tuple[str, dt.date]]:
    with path.open(newline="", encoding="utf-8-sig") as f:
        r = csv.DictReader(f)
        if not {"ori", "adoption_date"}.issubset(r.fieldnames or []):
            raise ValueError("CSV must contain ori,adoption_date")
        output, seen = [], set()
        for line, row in enumerate(r, 2):
            ori = (row.get("ori") or "").strip().upper()
            if not re.fullmatch(r"[A-Z0-9]{9}", ori):
                raise ValueError(f"Invalid ORI on line {line}: {ori!r}")
            if ori in seen:
                raise ValueError(f"Duplicate ORI {ori} on line {line}")
            seen.add(ori)
            output.append((ori, dt.date.fromisoformat(row["adoption_date"].strip())))
    if not output:
        raise ValueError("Empty input CSV")
    return output


@dataclass
class Incident:
    ori: str
    case: bytes
    cleared_exceptionally: str = "N"
    exceptional_month: str | None = None
    incident_month: str | None = None
    first_arrest: str | None = None
    offense_codes: list[str] = field(default_factory=list)
    person_counts: collections.Counter = field(default_factory=collections.Counter)
    mvt_stolen: int | None = None

    def clearance_month(self) -> str | None:
        if self.first_arrest and self.cleared_exceptionally in CLEAR_CODES:
            raise ValueError("Incident has both arrest and exceptional clearance: review master record")
        if self.cleared_exceptionally in CLEAR_CODES:
            return self.exceptional_month
        return self.first_arrest

    def offense_count(self) -> int | None:
        if not self.offense_codes:
            return None
        count = 0
        for code in set(self.offense_codes):
            if code in NOT_CRIMES:
                continue
            if code in PERSON:
                victims = self.person_counts.get(code, 0)
                if victims == 0:
                    return None
                count += victims
            elif code == "240":
                count += max(1, self.mvt_stolen or 1)
            else:
                count += 1
        return count


@dataclass
class Results:
    # clearance month
    totals: collections.Counter = field(default_factory=collections.Counter)
    incidents: collections.Counter = field(default_factory=collections.Counter)
    observed: set = field(default_factory=set)
    unknown: dict = field(default_factory=lambda: collections.defaultdict(list))
    agency_headers: set = field(default_factory=set)
    stats: collections.Counter = field(default_factory=collections.Counter)


def activity_flags(header: bytes, year: int) -> set[str]:
    """BH has Jan zero/incident/window flags at positions 234..269 (1-based)."""
    result = set()
    for month_num in range(1, 13):
        p = 233 + (month_num - 1) * 3
        if header[p:p+1] == b"Y" or header[p+1:p+2] == b"Y":
            result.add(f"{year}-{month_num:02d}")
    return result


@contextlib.contextmanager
def master_stream(path: Path):
    """Read ZIP's largest file without unzipping it (supports Deflate64)."""
    if path.suffix.lower() not in (".zip", ".txt", ".dat", ".enc"):
        raise ValueError(f"Unsupported file: {path}")
    if zipfile.is_zipfile(path):
        with zipfile.ZipFile(path) as z:
            files = [n for n in z.infolist() if not n.is_dir()]
            if not files:
                raise ValueError("Empty ZIP")
            info = max(files, key=lambda n: n.file_size)
            if info.compress_type == 9:
                exe = find_7zip()
                if exe is None:
                    raise RuntimeError(
                        "This NIBRS ZIP uses Deflate64 (method 9). Install 7-Zip "
                        "with: winget install 7zip.7zip  (then reopen PowerShell). "
                        "This script does not require crimepy or amos.")
                proc = subprocess.Popen(
                    [str(exe), "x", "-so", "-y", str(path.resolve()), info.filename],
                    stdout=subprocess.PIPE, stderr=subprocess.DEVNULL)
                try:
                    assert proc.stdout is not None
                    with proc.stdout as stream:
                        yield stream
                    if proc.wait() != 0:
                        raise RuntimeError(f"7-Zip could not decompress {path.name}")
                finally:
                    if proc.poll() is None:
                        proc.kill()
                    proc.wait()
            else:
                with z.open(info) as f:
                    yield f
    else:
        with path.open("rb") as f:
            yield f


def parse_year(path: Path, year: int, wanted: set[str], results: dict[str, Results],
               *, unit: str) -> dict:
    stats = collections.Counter()
    owner = ""
    current = None
    known_incidents = set()
    window = {}

    def add_event(ori: str, month: str | None, count: int | None, kind: str):
        if month is None:
            results[ori].stats["undated_clearances"] += 1
            return
        if count is None:
            results[ori].unknown[month].append("Cleared incident missing offense/victim segments")
            results[ori].stats["unknown_offense_units"] += 1
            return
        results[ori].totals[month] += count
        results[ori].incidents[month] += 1
        results[ori].stats["dated_cleared_incidents"] += 1

    def flush():
        nonlocal current
        if current is None:
            return
        key = (current.ori, current.case)
        if key in known_incidents:
            current = None
            return
        known_incidents.add(key)
        stats["unique_incidents"] += 1
        try:
            when = current.clearance_month()
        except ValueError as exc:
            for month in (current.first_arrest, current.exceptional_month):
                if month:
                    results[current.ori].unknown[month].append(str(exc))
            current = None
            return
        if when:
            count = 1 if unit == "incidents" else current.offense_count()
            add_event(current.ori, when, count, "normal")
        elif current.cleared_exceptionally in CLEAR_CODES:
            results[current.ori].stats["exceptional_without_date"] += 1
        current = None

    with master_stream(path) as stream:
        for raw in stream:
            line = raw.rstrip(b"\r\n")
            if len(line) < 13:
                continue
            level = line[:2]
            if level == b"BH":
                flush()
                owner = value(line[4:13]).upper()
                if owner in wanted:
                    results[owner].agency_headers.add(year)
                    results[owner].observed.update(activity_flags(line, year))
                    stats["matched_agencies"] += 1
                continue
            if owner not in wanted:
                continue
            if level == b"01":
                flush()
                stats["admin_records"] += 1
                current = Incident(
                    owner, line[13:25],
                    cleared_exceptionally=value(line[49:50]).upper(),
                    exceptional_month=yyyymm(line[50:58]),
                    incident_month=yyyymm(line[25:33]))
                continue
            if level in (b"02", b"03", b"04", b"06"):
                if current is None or current.case != line[13:25]:
                    results[owner].stats["orphan_segments"] += 1
                    continue
                if level == b"02":
                    code = value(line[33:36]).upper()
                    if code:
                        current.offense_codes.append(code)
                elif level == b"03":
                    if value(line[33:34]) == "7":
                        stolen = integer(line[53:55])
                        if stolen is not None:
                            current.mvt_stolen = max(current.mvt_stolen or 0, stolen)
                elif level == b"04":
                    codes = set(value(line[36 + i*3:39 + i*3]).upper() for i in range(10))
                    for code in codes & PERSON - NOT_CRIMES:
                        current.person_counts[code] += 1
                elif level == b"06":
                    stats["arrest_records"] += 1
                    when = yyyymm(line[47:55])
                    if when and (current.first_arrest is None or when < current.first_arrest):
                        current.first_arrest = when
                continue
            if level in (b"W1", b"W6"):
                flush()
                stats["window_records"] += 1
                key = (owner, line[13:25])
                record = window.setdefault(key, {"month": None, "codes": set(), "clear": False})
                if level == b"W1":
                    exceptional = value(line[49:50]).upper()
                    when = yyyymm(line[50:58])
                    code_start = 58
                    if exceptional in CLEAR_CODES:
                        record["clear"] = True
                        record["month"] = when
                else:
                    when = yyyymm(line[47:55])
                    code_start = 74
                    if value(line[73:74]) == "Y":
                        record["clear"] = True
                        record["month"] = when
                for k in range(10):
                    code = value(line[code_start + 3*k:code_start + 3*(k+1)]).upper()
                    if code:
                        record["codes"].add(code)
                continue
        flush()

    # one per case
    for (ori, case), w in window.items():
        if w["clear"]:
            if unit == "incidents":
                quantity = 1
            elif w["codes"] and not (w["codes"] & PERSON) and "240" not in w["codes"]:
                quantity = len(w["codes"] - NOT_CRIMES)
            else:
                quantity = None
            add_event(ori, w["month"], quantity, "window")
    return stats


def find_masters(folder: Path) -> dict[int, Path]:
    """Recognize common downloaded names; refuse two files for same year."""
    found = {}
    if not folder.is_dir():
        return found
    for p in folder.iterdir():
        if not p.is_file() or p.suffix.lower() not in (".zip", ".dat", ".txt", ".enc"):
            continue
        matches = re.findall(r"(?<!\d)((?:19|20)\d{2})(?!\d)", p.name)
        if len(matches) != 1:
            continue
        year = int(matches[0])
        if year in found:
            raise ValueError(f"Ambiguous master file year {year}: {found[year]} and {p}")
        found[year] = p
    return found


def find_7zip() -> Path | None:
    """Locate Windows 7-Zip or a 7z command on PATH, needed for Deflate64."""
    for name in ("7z", "7za", "7zz"):
        if found := shutil.which(name):
            return Path(found)
    if os.name == "nt":
        for root in (os.environ.get("ProgramFiles"),
                     os.environ.get("ProgramW6432"),
                     os.environ.get("ProgramFiles(x86)")):
            if root and (exe := Path(root) / "7-Zip" / "7z.exe").is_file():
                return exe
    return None


CDE_CATALOG = "https://cde.ucr.cjis.gov/LATEST/webapp/assets/JSON/downloads/masters.json"
CDE_SIGNED_URL = "https://cde.ucr.cjis.gov/LATEST/s3/signedurl"
HEADERS = {"User-Agent": "Mozilla/5.0 (compatible; academic NIBRS data research)"}


def get_json(url: str, params: dict[str, str] | None = None):
    if params:
        url += "?" + urllib.parse.urlencode(params)
    req = urllib.request.Request(url, headers=HEADERS)
    with urllib.request.urlopen(req, timeout=35) as res:
        return json.load(res)


def catalog_years() -> tuple[int, int]:
    data = get_json(CDE_CATALOG)
    if not isinstance(data, list):
        raise ValueError("CDE catalog response is not a list")
    for entry in data:
        if isinstance(entry, dict) and entry.get("id") == "nibrs":
            return int(entry.get("minYear", 1991)), int(entry["maxYear"])
    raise ValueError("CDE master catalog contains no NIBRS collection")


def signed_url(year: int) -> str:
    key = f"master_files/nibrs/nibrs-{year}.zip"
    data = get_json(CDE_SIGNED_URL, {"key": key})
    if not isinstance(data, dict) or not isinstance(data.get(key), str):
        raise ValueError(f"CDE returned no signed download URL for {year}: {str(data)[:200]}")
    url = data[key]
    if not url.startswith("https://"):
        raise ValueError("CDE signed link is not HTTPS")
    return url


def fetch_zip(year: int, dest: Path, *, max_failures: int = 5):
    """Download an FBI ZIP, resuming via Range after a new signed URL if needed."""
    part = dest.with_suffix(dest.suffix + ".part")
    dest.parent.mkdir(parents=True, exist_ok=True)
    failures = 0
    expected: int | None = None
    while True:
        before = part.stat().st_size if part.is_file() else 0
        try:
            url = signed_url(year)
            h = dict(HEADERS)
            if before:
                h["Range"] = f"bytes={before}-"
            req = urllib.request.Request(url, headers=h)
            with urllib.request.urlopen(req, timeout=90) as response:
                append = before > 0 and response.status == 206
                start = before if append else 0
                if not append:
                    expected = None
                content_range = response.headers.get("Content-Range", "")
                if append:
                    match = re.fullmatch(r"bytes (\d+)-(\d+)/(\d+|\*)", content_range)
                    if not match or int(match.group(1)) != before:
                        raise ValueError(f"Unexpected HTTP Content-Range: {content_range!r}")
                    if match.group(3).isdigit():
                        expected = int(match.group(3))
                length = int(response.headers.get("Content-Length", "0") or 0)
                if expected is None and length:
                    expected = start + length
                with part.open("ab" if append else "wb") as stream:
                    seen = start
                    while block := response.read(1024 * 1024):
                        stream.write(block)
                        seen += len(block)
                        if seen // (25 * 1024 * 1024) != (seen-len(block)) // (25 * 1024 * 1024):
                            target = f"/{expected / 1e6:,.0f}" if expected else ""
                            print(f"    {year}: {seen / 1e6:,.0f}{target} MB", flush=True)
            done = part.stat().st_size
            if expected and done < expected:
                raise OSError(f"incomplete download {done:,}/{expected:,} bytes")
            if not zipfile.is_zipfile(part):
                raise ValueError("download finished but does not contain a valid ZIP")
            with zipfile.ZipFile(part) as z:
                if not any(not info.is_dir() for info in z.infolist()):
                    raise ValueError("downloaded ZIP contains no file")
            os.replace(part, dest)
            print(f"    Saved {dest.name} ({dest.stat().st_size / 1e6:,.1f} MB)")
            return
        except (urllib.error.HTTPError, urllib.error.URLError, TimeoutError,
                ConnectionError, http.client.IncompleteRead, OSError) as exc:
            failures = 0 if part.is_file() and part.stat().st_size > before else failures + 1
            if failures >= max_failures:
                raise RuntimeError(f"CDE download failed after {max_failures} attempts: {exc}") from exc
            print(f"    Download interrupted; retrying ({type(exc).__name__}: {exc})", flush=True)
            time.sleep(min(2 + failures * 2, 10))


def download_masters(years: list[int], folder: Path) -> dict[int, str]:
    """Download only NIBRS master files, without crimepy/amos dependencies."""
    folder.mkdir(parents=True, exist_ok=True)
    existing = find_masters(folder)
    needed = [year for year in years if year not in existing]
    if not needed:
        return {}
    try:
        first, last = catalog_years()
    except Exception as exc:
        message = (f"FBI CDE master-file catalog inaccessible: {type(exc).__name__}: {exc}. "
                   "Download yearly NIBRS MASTER ZIPs manually from the CDE "
                   "Documents & Downloads page into the nibrs_master folder.")
        print(message, file=sys.stderr)
        return {year: message for year in needed}
    failures: dict[int, str] = {}
    print(f"FBI CDE master catalog: {first}-{last}")
    for year in needed:
        if not first <= year <= last:
            failures[year] = f"not listed as published in the CDE master catalog ({first}-{last})"
            continue
        print(f"Downloading FBI NIBRS master ZIP for {year} ...", flush=True)
        try:
            fetch_zip(year, folder / f"nibrs-{year}.zip")
        except Exception as exc:
            failures[year] = f"{type(exc).__name__}: {exc}"
            print(f"  {year}: {failures[year]}", file=sys.stderr, flush=True)
    return failures


def csv_write(path: Path, fields: list[str], rows: list[dict]):
    path.parent.mkdir(parents=True, exist_ok=True)
    tmp = path.with_suffix(path.suffix + ".tmp")
    with tmp.open("w", newline="", encoding="utf-8-sig") as f:
        w = csv.DictWriter(f, fieldnames=fields, extrasaction="ignore")
        w.writeheader()
        w.writerows(rows)
    os.replace(tmp, path)


def generate(agencies: list[tuple[str, dt.date]], years: dict[int, Path],
             *, unit: str, output: Path, failures: dict[int, str] | None = None):
    results = {ori: Results() for ori, _ in agencies}
    wanted = set(results)
    first = min(int(iso_month(d, -24)[:4]) for _, d in agencies)
    last = max(int(iso_month(d, +24)[:4]) for _, d in agencies)
    source_rows = []
    status_by_year = {}
    for year in range(first, last + 1):
        source = years.get(year)
        if source is None:
            why = (failures or {}).get(year) or "NIBRS master ZIP not supplied"
            status_by_year[year] = "master_missing"
            source_rows.append(dict(year=year, path="", status="missing", error=why))
            print(f"{year}: MISSING ({why})", flush=True)
            continue
        print(f"{year}: scanning {source} ...", flush=True)
        try:
            stat = parse_year(source, year, wanted, results, unit=unit)
            stat["year"] = year
            stat["path"] = str(source)
            stat["status"] = "ok"
            source_rows.append(stat)
            status_by_year[year] = "ok"
            print(f"  matched {stat.get('matched_agencies', 0)} agencies; "
                  f"{stat.get('unique_incidents', 0)} incident records", flush=True)
        except Exception as e:
            status_by_year[year] = "master_error"
            source_rows.append(dict(year=year, path=str(source), status="error",
                                    error=f"{type(e).__name__}: {e}"))
            for r in results.values():
                for key in list(r.totals):
                    if key[:4] == str(year):
                        del r.totals[key]
                for key in list(r.incidents):
                    if key[:4] == str(year):
                        del r.incidents[key]
                r.observed = {x for x in r.observed if x[:4] != str(year)}
                for key in list(r.unknown):
                    if key[:4] == str(year):
                        del r.unknown[key]
            print(f"  ERROR: {type(e).__name__}: {e}", file=sys.stderr, flush=True)

    main_rows, audit_rows = [], []
    summary = collections.Counter()
    for ori, adoption in agencies:
        r = results[ori]
        row = {"ori": ori, "adoption_date": adoption.isoformat()}
        for offset in OFFSETS:
            month = iso_month(adoption, offset)
            year = int(month[:4])
            observed = month in r.observed
            count = r.totals.get(month, 0)
            why = r.unknown.get(month, [])
            if status_by_year.get(year) != "ok":
                state = status_by_year.get(year, "master_missing")
                v = ""
                comment = "year's master file missing/failed"
            elif why:
                state = "unknown_offense_count"
                v = ""
                comment = " | ".join(sorted(set(why)))
            elif year not in r.agency_headers:
                state = "agency_not_in_master"
                v = ""
                comment = "agency has no NIBRS BH reporting header"
            elif observed:
                state = "observed"
                v = count
                comment = ""
            elif count > 0:
                state = "clearance_without_monthly_reporting_flag"
                v = count
                comment = "Check NIBRS BH flags for this agency/month"
            else:
                state = "not_reporting"
                v = ""
                comment = "No NIBRS zero/incident report flag; not zero"
            row[column(offset)] = v
            summary[state] += 1
            audit_rows.append({"ori": ori, "adoption_date": adoption.isoformat(),
                               "relative_month": offset, "calendar_month": month,
                               "status": state, "clearance_count": v,
                               "known_clearances": count, "reporting_flag": int(observed),
                               "master_file": str(years.get(year, "")), "comments": comment})
        main_rows.append(row)
    fields = ["ori", "adoption_date"] + [column(n) for n in OFFSETS]
    csv_write(output, fields, main_rows)
    audit_path = output.with_name(output.stem + "_audit.csv")
    csv_write(audit_path, AUDIT_FIELDS, audit_rows)
    source_path = output.with_name(output.stem + "_sources.csv")
    csv_write(source_path, SOURCE_FIELDS, source_rows)
    print(f"\nDONE: {output} ({len(main_rows)} agencies, {len(fields)} columns)")
    print(f"Monthly audit: {audit_path}")
    print(f"Source audit:  {source_path}")
    print("Statuses:", ", ".join(f"{k}={n}" for k, n in sorted(summary.items())))
    print("Missing/unknown NIBRS months are blank, not zero.")
    return main_rows, audit_rows


def fixture_line(level: str, width=270, **data) -> bytes:
    positions = dict(ori=(4, 13), case=(13, 25), incident_date=(25, 33),
                     exceptional=(49, 50), exceptional_date=(50, 58),
                     offense_code=(33, 36), arrest_date=(47, 55),
                     victim_codes=(36, 66), stolen=(53, 55),
                     property_type=(33, 34), window_flag=(73, 74))
    bits = bytearray(b" " * width)
    bits[:2] = level.encode("ascii")
    for name, text_ in data.items():
        if name not in positions:
            raise ValueError(name)
        a, b = positions[name]
        text_ = str(text_).encode("ascii")
        if len(text_) > b-a:
            raise ValueError(f"{name} too long")
        bits[a:a+len(text_)] = text_
    return bytes(bits)


def self_test():
    agency = "CA0380100"
    with tempfile.TemporaryDirectory() as tmp:
        d = Path(tmp)
        bh = bytearray(fixture_line("BH", ori=agency))
        for month in [7, 9, 10, 11]:
            bh[233 + (month-1)*3 + 1] = ord("Y")
        a = "TESTCASE0001"
        b = "TESTCASE0002"
        c = "OLDCASE00001"
        lines = [bytes(bh),
                 fixture_line("01", ori=agency, case=a, incident_date="20230603", exceptional="N"),
                 fixture_line("02", ori=agency, case=a, offense_code="13A"),
                 fixture_line("02", ori=agency, case=a, offense_code="220"),
                 fixture_line("04", ori=agency, case=a, victim_codes="13A"),
                 fixture_line("04", ori=agency, case=a, victim_codes="13A"),
                 fixture_line("06", ori=agency, case=a, arrest_date="20230715"),
                 fixture_line("06", ori=agency, case=a, arrest_date="20230803"),
                 fixture_line("01", ori=agency, case=b, incident_date="20230604",
                              exceptional="B", exceptional_date="20230901"),
                 fixture_line("02", ori=agency, case=b, offense_code="220"),
                 fixture_line("W6", ori=agency, case=c, arrest_date="20231003", window_flag="Y"),
                 ]
        z = d / "nibrs-2023.zip"
        with zipfile.ZipFile(z, "w", compression=zipfile.ZIP_DEFLATED) as f:
            f.writestr("MASTER2023.DAT", b"\r\n".join(lines) + b"\r\n")
        counts, audit = generate([(agency, dt.date(2023, 7, 10))], {2023: z},
                                 unit="offenses", output=d / "check.csv")
        by = {r["calendar_month"]: r for r in audit}
        assert counts[0][column(0)] == 3, counts[0]
        assert by["2023-09"]["clearance_count"] == 1
        assert by["2023-08"]["status"] == "not_reporting"
        assert by["2023-10"]["status"] == "unknown_offense_count"
        assert by["2023-11"]["clearance_count"] == 0
        assert counts[0][column(-1)] == ""
        counts2, audit2 = generate([(agency, dt.date(2023, 7, 10))], {2023: z},
                                   unit="incidents", output=d / "check_incidents.csv")
        by2 = {r["calendar_month"]: r for r in audit2}
        assert by2["2023-07"]["clearance_count"] == 1
        assert by2["2023-10"]["clearance_count"] == 1
    print("PASS: true NIBRS fixed-width, victim-weighted offenses, dates, window safeguards, reporting flags and CSV")


def main():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("--input", type=Path, default=Path(__file__).with_name("flock_agency_adoption_dates.csv"))
    p.add_argument("--masters", type=Path, default=Path(__file__).with_name("nibrs_master"))
    p.add_argument("--output", type=Path, default=Path("nibrs_true_monthly_clearances_126.csv"))
    p.add_argument("--download", action="store_true", help="Download available FBI NIBRS master ZIPs via the CDE website (no third-party packages)")
    p.add_argument("--unit", choices=["offenses", "incidents"], default="offenses")
    p.add_argument("--self-test", action="store_true")
    args = p.parse_args()
    if args.self_test:
        self_test()
        return
    agencies = read_agencies(args.input)
    first = min(int(iso_month(d, -24)[:4]) for _, d in agencies)
    last = max(int(iso_month(d, +24)[:4]) for _, d in agencies)
    required_years = list(range(first, last + 1))
    print(f"NIBRS MASTER files only | {len(agencies)} agencies | years {first}-{last} | unit={args.unit}")
    print("Using FBI NIBRS MASTER files; FBI API key not required.")
    failures = download_masters(required_years, args.masters) if args.download else {}
    masters = find_masters(args.masters)
    if not masters:
        raise SystemExit(
            "No NIBRS master files were downloaded or found. No data CSV written.\n"
            "Manual fallback: download NIBRS MASTER ZIPs from the FBI CDE "
            "Documents & Downloads page into the nibrs_master folder "
            "(named nibrs-YYYY.zip), then run the script without --download.")
    generate(agencies, masters, unit=args.unit, output=args.output, failures=failures)


if __name__ == "__main__":
    main()
