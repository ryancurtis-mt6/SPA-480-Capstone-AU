#!/usr/bin/env python3
"""Build 49-month NIBRS Group A offense-based clearance rates from LOCAL FBI masters.
No API, no downloads, no third-party Python dependencies.
Rates are COHORT clearance rates: cleared Group A offense units among offenses
in incidents dated in each month, as reflected in the supplied master snapshots.
This is NOT clearances in the clearance month / offenses in incident month.
"""
from __future__ import annotations
import argparse, csv, collections, datetime as dt, os, sys
from pathlib import Path
from nibrs_true_monthly_clearances import (
    Incident, master_stream, find_masters, read_agencies, iso_month, value, yyyymm,
    integer, activity_flags, CLEAR_CODES, PERSON, NOT_CRIMES, OFFSETS, column,
    csv_write
)


def data_columns(prefix):
    return [column(i, prefix) for i in OFFSETS]


def parse_snapshots(masters, wanted, all_months):
    """One incident per ORI/case across snapshots; newest valid snapshot wins."""
    cases = {}
    observed = set()
    headers = set()
    sources = []
    unexpected = collections.Counter()
    for year, path in sorted(masters.items()):
        print(f"Reading {year}: {path.name}", flush=True)
        owner = ''
        current = None
        window = {}
        valid = 0
        def flush():
            nonlocal current, valid
            if current is None:
                return
            x = current
            current = None
            if x.incident_month is None:
                unexpected['invalid_incident_date'] += 1
                return
            if x.incident_month not in all_months:
                return
            count = x.offense_count()
            cleared = bool(x.first_arrest or x.cleared_exceptionally in CLEAR_CODES)
            problem = ''
            if count is None:
                problem = 'missing offense or victim information'
            if x.first_arrest and x.cleared_exceptionally in CLEAR_CODES:
                problem = 'both arrest and exceptional clearance recorded'
            key = (x.ori, x.case)
            prev = cases.get(key)
            if prev is None or year >= prev[0]:
                cases[key] = (year, x.incident_month, count, cleared, problem)
            valid += 1
        try:
            with master_stream(path) as stream:
                for raw in stream:
                    line = raw.rstrip(b'\r\n')
                    if len(line) < 13:
                        continue
                    typ = line[:2]
                    if typ == b'BH':
                        flush()
                        owner = value(line[4:13]).upper()
                        if owner in wanted:
                            headers.add((owner, year))
                            observed.update((owner, month) for month in activity_flags(line, year))
                        continue
                    if owner not in wanted:
                        continue
                    if typ == b'01':
                        flush()
                        current = Incident(
                            owner, line[13:25],
                            cleared_exceptionally=value(line[49:50]).upper(),
                            exceptional_month=yyyymm(line[50:58]),
                            incident_month=yyyymm(line[25:33]))
                    elif typ in (b'02', b'03', b'04', b'06'):
                        if current is None or current.case != line[13:25]:
                            unexpected['orphan_segment'] += 1
                            continue
                        if typ == b'02':
                            code = value(line[33:36]).upper()
                            if code: current.offense_codes.append(code)
                        elif typ == b'03':
                            if value(line[33:34]) == '7':
                                stolen = integer(line[53:55])
                                if stolen is not None:
                                    current.mvt_stolen = max(current.mvt_stolen or 0, stolen)
                        elif typ == b'04':
                            codes = set(value(line[36+i*3:39+i*3]).upper() for i in range(10))
                            for code in (codes & PERSON) - NOT_CRIMES:
                                current.person_counts[code] += 1
                        elif typ == b'06':
                            when = yyyymm(line[47:55])
                            if when and (current.first_arrest is None or when < current.first_arrest):
                                current.first_arrest = when
                    elif typ in (b'W1', b'W6'):
                        flush()
                        k = (owner, line[13:25])
                        w = window.setdefault(k, {'month': None, 'clear': False, 'codes': set()})
                        if typ == b'W1':
                            w['month'] = yyyymm(line[25:33])
                            w['clear'] = w['clear'] or value(line[49:50]).upper() in CLEAR_CODES
                            start = 58
                        else:
                            w['clear'] = w['clear'] or value(line[73:74]).upper() == 'Y'
                            start = 74
                        for i in range(10):
                            code = value(line[start + i*3 : start + (i+1)*3]).upper()
                            if code: w['codes'].add(code)
                flush()
            for (ori, case), w in window.items():
                month = w['month']
                if month in all_months:
                    key = (ori, case)
                    previous = cases.get(key)
                    if previous is None or year >= previous[0]:
                        cases[key] = (year, month, None, w['clear'], 'time-window record: offense units not verifiable')
            sources.append({'year': year, 'file': str(path), 'status': 'ok', 'records_read': valid})
        except Exception as exc:
            raise RuntimeError(f'Cannot safely parse {path}; stopped without writing misleading output: {exc}') from exc
    return cases, observed, headers, sources, unexpected


def write_outputs(agencies, masters, output):
    month_sets = {ori: [iso_month(date, k) for k in OFFSETS] for ori, date in agencies}
    all_months = {m for months in month_sets.values() for m in months}
    cases, observed, headers, sources, unexpected = parse_snapshots(masters, {a for a, _ in agencies}, all_months)
    reported = collections.Counter()
    cleared = collections.Counter()
    flagged = collections.Counter()
    incident_seen = set()
    for (ori, case), (source_year, month, offense_n, is_cleared, problem) in cases.items():
        key = (ori, month)
        incident_seen.add(key)
        if problem or offense_n is None:
            flagged[key] += 1
            continue
        reported[key] += offense_n
        if is_cleared:
            cleared[key] += offense_n
    output_rows, audit_rows = [], []
    for ori, date in agencies:
        row = {'ori': ori, 'adoption_date': date.isoformat()}
        for offset, month in zip(OFFSETS, month_sets[ori]):
            key = (ori, month)
            count = reported[key]
            unknown = flagged[key]
            is_observed = key in observed
            if unknown:
                status = 'uncertain_offense_counts'
            elif is_observed and count:
                status = 'ok'
            elif is_observed:
                status = 'no_reported_group_a_offenses'
            elif count:
                status = 'offenses_without_reporting_flag'
            else:
                status = 'not_reporting_or_not_in_master'
            # missing != zero
            valid = status == 'ok'
            names = {p: column(offset, p) for p in ('all_reported', 'all_clearance_cohort', 'all_clearance_rate')}
            row[names['all_reported']] = count if valid else (0 if status == 'no_reported_group_a_offenses' else '')
            row[names['all_clearance_cohort']] = cleared[key] if valid else (0 if status == 'no_reported_group_a_offenses' else '')
            row[names['all_clearance_rate']] = round(100 * cleared[key] / count, 6) if valid else ''
            audit_rows.append({
                'ori': ori, 'adoption_date': date.isoformat(), 'relative_month': offset,
                'calendar_month': month, 'status': status, 'reported_offenses': row[names['all_reported']],
                'cleared_offenses': row[names['all_clearance_cohort']],
                'clearance_rate_pct': row[names['all_clearance_rate']],
                'unverifiable_incidents': unknown, 'reporting_flag': int(is_observed)
            })
        output_rows.append(row)
    fields = ['ori', 'adoption_date'] + data_columns('all_clearance_rate')
    csv_write(output, fields, output_rows)
    csv_write(output.with_name(output.stem + '_audit.csv'), list(audit_rows[0]), audit_rows)
    csv_write(output.with_name(output.stem + '_sources.csv'), list(sources[0]), sources)
    print(f'Wrote {output}: {len(output_rows)} agencies, {len(fields)} columns')
    print('Statuses:', dict(collections.Counter(x['status'] for x in audit_rows)))
    print('Important: these are clearance rates for incident-month cohorts, as of the supplied FBI master snapshots.')
    return output_rows, audit_rows


def self_test():
    from nibrs_true_monthly_clearances import fixture_line
    import tempfile, zipfile
    agency='CA0380100'
    with tempfile.TemporaryDirectory() as d:
        folder=Path(d)
        month=dt.date(2023,7,1)
        bh=bytearray(fixture_line('BH',ori=agency))
        p=233+(7-1)*3
        bh[p:p+1]=b'Y'
        data=[bytes(bh),
              fixture_line('01',ori=agency,case='A',incident_date='20230712',exceptional='N'),
              fixture_line('02',ori=agency,case='A',offense_code='220'),
              fixture_line('06',ori=agency,case='A',arrest_date='20230801'),
              fixture_line('01',ori=agency,case='B',incident_date='20230713',exceptional='N'),
              fixture_line('02',ori=agency,case='B',offense_code='220')]
        f=folder/'nibrs-2023.zip'
        with zipfile.ZipFile(f,'w',zipfile.ZIP_DEFLATED) as z:
            z.writestr('master.dat', b'\n'.join(data)+b'\n')
        rows,audit=write_outputs([(agency,month)], {2023:f}, folder/'test.csv')
        col=column(0,'all_clearance_rate')
        assert rows[0][col] == 50.0, rows[0][col]
        assert rows[0][column(0,'all_reported')] == 2
        assert rows[0][column(0,'all_clearance_cohort')] == 1
        assert rows[0][column(1,'all_clearance_rate')] == ''
        print('PASS: 2 July offenses, 1 arrested in August -> July cohort rate 50%; absent August blank.')


def main():
    ap=argparse.ArgumentParser(description=__doc__)
    ap.add_argument('--input', default='flock_agency_adoption_dates.csv')
    ap.add_argument('--masters', default='nibrs_master')
    ap.add_argument('--output', default='nibrs_49_month_clearance_rates.csv')
    ap.add_argument('--self-test',action='store_true')
    args=ap.parse_args()
    if args.self_test:
        self_test(); return
    agencies=read_agencies(Path(args.input))
    masters=find_masters(Path(args.masters))
    if not masters:
        ap.error(f'No existing master files in {args.masters!r}; none will be downloaded')
    needed={int(iso_month(date,n)[:4]) for _,date in agencies for n in OFFSETS}
    missing=sorted(needed-set(masters))
    if missing:
        print(f'WARNING: Missing master years {missing}. Affected months will remain blank.',file=sys.stderr)
    write_outputs(agencies,masters,Path(args.output))
if __name__=='__main__': main()
