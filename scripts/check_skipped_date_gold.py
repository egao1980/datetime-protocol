# /// script
# requires-python = ">=3.12"
# dependencies = ["tzdata"]
# ///
"""Cross-check data/tests/skipped-date-gold.sexp (java.time) against Python
zoneinfo. zoneinfo has no question for a whole date; a local time exists when
it survives the way to UTC and back, and a date exists when its first or its
last second does. Prints "N of M agree"."""
import re
from datetime import date, datetime, time, timezone
from pathlib import Path
from zoneinfo import ZoneInfo


def time_exists(day, clock, zone):
    local = datetime.combine(day, clock, zone)
    back = local.astimezone(timezone.utc).astimezone(zone)
    return back.replace(tzinfo=None) == local.replace(tzinfo=None)


def exists(day, zone):
    return time_exists(day, time(0), zone) or time_exists(day, time(23, 59, 59), zone)


text = (Path(__file__).parent.parent / "data/tests/skipped-date-gold.sexp").read_text()
skipped, kept = text.split(":kept")
cases = [(zone, date.fromisoformat(day), wanted)
         for part, wanted in ((skipped, False), (kept, True))
         for zone, day in re.findall(r'\("([^"]+)" "([^"]+)"\)', part)]
wrong = [(zone, str(day)) for zone, day, wanted in cases if exists(day, ZoneInfo(zone)) != wanted]
print(f"{len(cases) - len(wrong)} of {len(cases)} agree", *wrong)
