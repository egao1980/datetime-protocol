#!/usr/bin/env python3
"""Freeze the first dates of date-level RRULEs into data/tests/rrule-gold.sexp.

    uv run --no-project --with python-dateutil==2.9.0.post0 python -I scripts/generate_rrule_gold.py

Reference: python-dateutil rrulestr. It never reads the Lisp. Left out: BYDAY lists
that mix plain and numbered days (MO,2FR); dateutil keeps only days that match
both, RFC 5545 3.3.10 reads the list as alternatives.
"""

from __future__ import annotations

from datetime import datetime
from itertools import islice
from pathlib import Path

from dateutil.rrule import rrulestr

ROOT = Path(__file__).resolve().parents[1]
OUT = ROOT / "data" / "tests" / "rrule-gold.sexp"
ROWS = 15
STARTS = [(2026, 1, 1), (2024, 2, 29), (2025, 8, 31)]
RULES = [
    # YEARLY: no BY part, BYMONTH, BYMONTHDAY, BYDAY, and their mixes
    "FREQ=YEARLY",
    "FREQ=YEARLY;INTERVAL=3",
    "FREQ=YEARLY;BYMONTH=3,9",
    "FREQ=YEARLY;BYMONTHDAY=5",
    "FREQ=YEARLY;BYMONTHDAY=5,-1",
    "FREQ=YEARLY;INTERVAL=2;BYMONTHDAY=31",
    "FREQ=YEARLY;BYMONTH=1,3;BYMONTHDAY=5,20",
    "FREQ=YEARLY;BYDAY=MO",
    "FREQ=YEARLY;BYDAY=20MO",
    "FREQ=YEARLY;BYDAY=-1SU,2FR",
    "FREQ=YEARLY;BYDAY=53TH",
    "FREQ=YEARLY;BYDAY=FR;BYMONTHDAY=13",
    "FREQ=YEARLY;BYMONTH=1;BYDAY=FR;BYMONTHDAY=13,20",
    "FREQ=YEARLY;BYMONTH=11;BYDAY=4TH",
    "FREQ=YEARLY;BYMONTH=6,7;BYDAY=TH",
    "FREQ=YEARLY;BYDAY=MO;BYSETPOS=2",
    "FREQ=YEARLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-1,1",
    "FREQ=YEARLY;BYMONTHDAY=1,15;BYSETPOS=3,-1",
    "FREQ=YEARLY;BYMONTH=3,9;BYDAY=SU;BYSETPOS=5",
    # MONTHLY
    "FREQ=MONTHLY",
    "FREQ=MONTHLY;BYMONTHDAY=31,-1",
    "FREQ=MONTHLY;BYDAY=FR;BYMONTHDAY=13",
    "FREQ=MONTHLY;BYMONTH=1,4;BYDAY=FR;BYMONTHDAY=13,14",
    "FREQ=MONTHLY;BYDAY=2MO,-1FR",
    "FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-1",
    "FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=2,1",
    "FREQ=MONTHLY;INTERVAL=5;BYDAY=-2SA",
    # WEEKLY, DAILY
    "FREQ=WEEKLY",
    "FREQ=WEEKLY;INTERVAL=2;BYDAY=SU,TU;WKST=SU",
    "FREQ=WEEKLY;INTERVAL=2;BYDAY=SU,TU;WKST=MO",
    "FREQ=WEEKLY;BYMONTH=2;BYDAY=TU,TH",
    "FREQ=DAILY;INTERVAL=10",
    "FREQ=DAILY;BYMONTH=1;BYDAY=SA,SU",
    "FREQ=DAILY;BYMONTHDAY=13;BYDAY=FR",
]


def main() -> None:
    lines = [";; First dates of date-level RRULEs, python-dateutil 2.9.0 (scripts/generate_rrule_gold.py).",
             ";; Row: (RULE (Y M D of DTSTART) (Y M D) ...).", "("]
    n = 0
    for rule in RULES:
        for start in STARTS:
            dates = list(islice(rrulestr(rule, dtstart=datetime(*start)), ROWS))
            assert len(dates) == ROWS, (rule, start)
            body = " ".join(f"({d.year} {d.month} {d.day})" for d in dates)
            lines.append(f' ("{rule}" ({start[0]} {start[1]} {start[2]}) {body})')
            n += 1
    lines.append(")")
    OUT.write_text("\n".join(lines) + "\n", encoding="utf-8")
    print(f"{n} rows -> {OUT.relative_to(ROOT)}")


if __name__ == "__main__":
    main()
