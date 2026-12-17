# /// script
# requires-python = ">=3.12"
# dependencies = ["tzdata"]
# ///
"""Cross-check data/tests/zone-gap-gold.sexp (java.time) against Python
zoneinfo, fold=0. Prints "N of M agree" on the epoch seconds."""
import re
import sys
from datetime import datetime
from pathlib import Path
from zoneinfo import ZoneInfo

text = (Path(__file__).parent.parent / "data/tests/zone-gap-gold.sexp").read_text()
cases = re.findall(r'\(:zone "([^"]+)" :local "([^"]+)" :kind :(\w+) :result "[^"]+" :epoch (-?\d+)\)', text)
agree = 0
for zone, local, kind, epoch in cases:
    got = int(datetime.fromisoformat(local).replace(tzinfo=ZoneInfo(zone), fold=0).timestamp())
    if got == int(epoch):
        agree += 1
    else:
        print(f"differ: {zone} {local} ({kind}) java {epoch} python {got}", file=sys.stderr)
print(f"{agree} of {len(cases)} agree")
