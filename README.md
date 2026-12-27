# datetime-protocol

Lispy **CLOS** date/time protocol for [cl-stack](https://github.com/egao1980/cl-stack): instants, durations, periods, calendar dates, and time zones. The core depends only on [`locale-protocol`](https://github.com/egao1980/locale-protocol).

| System | Nick | Role |
|--------|------|------|
| `datetime-protocol` | `stack-datetime` | `instant`/`duration`/`period`/`date`/`moment`/`zoned-moment`, chronology, clock, time zone, ISO 8601/RFC 3339/RFC 7231, `parse-time-range` |
| `datetime-protocol/calendars` | — | Easter, Hebrew, Islamic, Solar Hijri (Persian), Ethiopian; solar and lunar astronomy; Chinese lunisolar; Jewish/Muslim sunrise–sunset ritual times |

**Not here:** IANA zone data itself → [`cl-stack-tzdata`](https://github.com/egao1980/cl-stack-tzdata) (soft dependency: a system that needs named zones lists it in `:depends-on`).

## Shape

This protocol deliberately avoids `java.time`'s vocabulary — no `LocalDateTime`, `ZonedDateTime`, `YearMonth`, or `plusDays`/`atZone`-style methods:

| Concept | This protocol |
|---------|----------------|
| Exact point on the timeline | `instant` (Unix seconds + nanos) |
| Exact span of time | `duration` |
| Calendar-based span (Y/M/D) | `period` |
| Calendar date | `date` (Rata Die fixed-day number; RD 1 = proleptic Gregorian 0001-01-01) |
| Time within a day | `time-of-day` |
| Zone-naive date + time | `moment` |
| `moment` anchored to a zone/offset | `zoned-moment` |
| Year + month, no day | `calendar-month` |
| Recurring month/day (holidays, birthdays) | `annual-date` |
| Half-open span of instants | `interval` |

Arithmetic is done through shadowed operators (`+ - < <= > >= = /= min max`) backed by exported generic functions (`plus`, `minus`, `less`, `value=`, ...) with a numeric fallback to `cl:+` etc., plus Lisp-shaped `date+`/`date-`/`with-fields` for callers who don't want to `:use` the shadowed package.

```lisp
(asdf:load-system "datetime-protocol")
(use-package :stack-datetime)

(+ (make-date 2024 1 31) (months 1))       ; => error (month overflow, default :error)
(date-add (make-date 2024 1 31) :months 1 :overflow :clamp)  ; => #<DATE 2024-02-29>
(- (make-date 2024 1 11) (make-date 2024 1 1))               ; => 10 (days)
(print-rfc3339 (parse-rfc3339 "2024-10-27T08:00:00-04:00"))  ; roundtrip
(print-rfc3339 (now) :fraction-digits 3)    ; => "2026-12-08T10:15:00.250Z" (ms)
(print-rfc3339 (instant-in-zone (now) (local-offset-zone)))  ; => "2026-12-08T11:15:00.25+01:00"
(parse-rfc3339 "2020-02-30T00:00:00Z")      ; => DATETIME-PARSE-ERROR (fields are range-checked)
(parse-rfc3339 "2024-10-27T08:00:00+0200" :strict t)  ; => DATETIME-PARSE-ERROR (RFC 3339 grammar only)
(parse-rfc3339 "2022-07-08T00:14:07Z[Europe/London][u-ca=chinese]")
;; => #<ZONED-MOMENT ...>, (("u-ca" "chinese" NIL))   ; RFC 9557 suffixes
(parse-rfc3339-time "15:59:60-08:00")       ; => #<TIME-OF-DAY 15:59:59>, -28800 (leap second)
(parse-iso-duration "P1Y2M3DT4H5M6S")       ; => #<PERIOD 1Y 2M 3D>, #<DURATION 14706 s>
(parse-iso-duration "PT0.5S" :strict t)     ; => DATETIME-PARSE-ERROR (RFC 3339 App. A)
(with-fields (make-date 2024 2 29) :year 2023 :overflow :clamp)  ; => #<DATE 2023-02-28>
```

Time zones work with just `+utc+`/fixed offsets out of the box; loading [`cl-stack-tzdata`](https://github.com/egao1980/cl-stack-tzdata) unlocks named IANA zones, DST gap/overlap resolution (`:on-gap`/`:on-overlap` `:earlier`/`:later`/`:strict`), and history-aware zone-id aliases. Since 0.11.0 a lookup never loads it for you: put it in your `:depends-on` (`tzdata-available-p` tells whether it is loaded).

```lisp
(asdf:load-system "cl-stack-tzdata")
(moment-in-zone (parse-moment "2024-03-10T02:30:00") (resolve-zone-id "America/New_York"))
;; => #<ZONED-MOMENT 2024-03-10T03:30:00-04:00>  ; gap: moved later by its length (java.time, zoneinfo fold=0)
(moment-in-zone (parse-moment "2024-03-10T02:30:00") (resolve-zone-id "America/New_York") :on-gap :strict)
;; => NONEXISTENT-LOCAL-TIME
```

`:on-gap` / `:on-overlap` pick the offset in force before (`:earlier`, the default for both) or after (`:later`) the change, or signal (`:strict`). A gap result is normalised: its fields agree with the zone, so `:later` above gives `01:30:00-05:00`. Gap and overlap results are checked against `java.time` in `data/tests/zone-gap-gold.sexp` (`java scripts/GenerateZoneGapGold.java`; `uv run scripts/check_zone_gap_gold.py` cross-checks Python zoneinfo).

### Dates a zone left out

A `date` has no zone, so it can't tell that a day never happened somewhere. `local-date-exists-p` (0.10.0) asks a zone:

```lisp
(local-date-exists-p (make-date 2011 12 30) (resolve-zone-id "Pacific/Apia"))       ; => NIL, Samoa crossed the date line
(local-date-exists-p (make-date 2011 12 30) (resolve-zone-id "Pacific/Pago_Pago"))  ; => T
```

A date counts when any part of it happened, so a DST gap at midnight does not remove it. Nothing else changes: `moment-in-zone` still moves 30 December 12:00 in Samoa to 31 December 12:00 (or signals with `:on-gap :strict`), and date arithmetic knows no zone.

java.time and Python zoneinfo agree on the dates (every one a zone in TZDB 2026e left out: `data/tests/skipped-date-gold.sexp`, `java scripts/GenerateSkippedDateGold.java`, `uv run scripts/check_skipped_date_gold.py`). Neither has this question, and they differ in what they do with such a date: `LocalDate.atStartOfDay(zone)` and `ZonedDateTime.of` move to 31 December; a Python `datetime` keeps 30 December and moves only when converted to another zone and back.

### Invalid fields

Starting with 0.9.0, `make-date` signals `invalid-date` (a `datetime-arithmetic-error`) for a month outside 1–12 or a day outside that month. Its readers are `invalid-date-year`, `invalid-date-month` and `invalid-date-day`. To request the previous rollover behavior, invoke the `normalize-date` restart. For compatibility, month zero maps to January of the supplied year.

```lisp
(handler-bind ((invalid-date (lambda (c)
                               (invoke-restart (find-restart 'normalize-date c)))))
  (make-date 2026 2 31))  ; => #<DATE 2026-03-03>
```

Since 0.11.0 `make-time-of-day`, `make-annual-date`, `make-islamic-date` and `make-hebrew-date` check their fields too and signal `datetime-arithmetic-error`: no `(make-time-of-day 1 90)`, no 30 February.

## Calendars

`datetime-protocol/calendars` adds enough of the Hebrew, Islamic, and Easter computus to drive holiday rules:

```lisp
(asdf:load-system "datetime-protocol/calendars")
(easter-western 2024)   ; => #<DATE 2024-03-31>
(easter-orthodox 2024)  ; => #<DATE 2024-05-05>
(rosh-hashanah 5785)    ; => #<DATE 2024-10-03>
(passover 5785)         ; => #<DATE 2025-04-13> (15 Nisan 5785)
```

### Lunisolar (Chinese, Korean, Vietnamese)

One engine, GB/T 33661-2017 rules; the calendars differ only in the meridian of the civil day, passed as `:zone`:

```lisp
(chinese-new-year-date 2027)                                 ; => 2027-02-06 (UTC+8)
(chinese-new-year-date 2027 :zone +korea-lunisolar-zone+)    ; => 2027-02-07 (설날, KST)
(chinese-new-year-date 2030 :zone +vietnam-lunisolar-zone+)  ; => 2030-02-02 (Tết, UTC+7)
(zhongqiu-date 2033)                                         ; => 2033-09-08
(chinese-lunar-date 2033 11 1 :leap t)                       ; => 2033-12-22 (闰十一月)
(lunisolar-from-fixed (date-rd (make-date 2024 2 9)))        ; => 2023 12 NIL 30
```

| Zone | Meridian | Fitted to |
|------|----------|-----------|
| `+china-lunisolar-zone+` (default) | UTC+8 | [HKO](https://www.hko.gov.hk/en/gts/time/conversion.htm), every month 1929–2100 |
| `+korea-lunisolar-zone+` | UTC+8 to 1911, UTC+9 from 1912 | [KASI](https://astro.kasi.re.kr/life/pageView/8), every month 1900–2050 |
| `+vietnam-lunisolar-zone+` | UTC+8 to 1967, UTC+7 from 1968 (Decision 121-CP) | Hồ Ngọc Đức tables, every month 1929–2100 |

`:zone` also takes hours (`9`) or an `astro-location`; `make-lunisolar-zone` builds a historical schedule. `fixed-from-lunisolar` signals `invalid-lunisolar-date` (restarts `use-value`, and `continue` for a missing leap month). Month-start gold: [`data/tests/LUNISOLAR.md`](data/tests/LUNISOLAR.md).

### Solar Hijri (Persian)

The official calendar of Iran, astronomical: 1 Farvardin is the day of the March equinox when it falls before noon in Tehran, else the next day (months of 31 × 6, 30 × 5, then Esfand 29 or 30).

```lisp
(persian-new-year-date 2025)              ; => 2025-03-21 (1 Farvardin 1404)
(fixed-from-persian 1403 12 29)           ; => RD of 2025-03-19
(persian-from-fixed (date-rd (make-date 2024 3 20)))  ; => 1403 1 1
(persian-leap-year-p 1403)                ; => T
(persian-dates-in-gregorian-year 2024 12 29)  ; => (2024-03-19)
```

Gold: every 1 Farvardin 1206–1498 from the leap-year table of the Calendar Center, Institute of Geophysics, University of Tehran (`data/tests/persian-gold.sexp`, `uv run --no-project --with pypdf python -I scripts/generate_persian_gold.py`).

### Ethiopian (Ethiopic)

Twelve months of 30 days and Pagume of 5 days, 6 when the Ethiopian year mod 4 is 3, so 1 Meskerem (Enkutatash) is 12 September in the Gregorian year before a leap year and 11 September otherwise (1900–2099).

```lisp
(ethiopic-new-year-date 2023)                    ; => 2023-09-12 (1 Meskerem 2016)
(ethiopic-dates-in-gregorian-year 2024 1 17)      ; => (2024-09-27), Meskel
(ethiopic-from-fixed (date-rd (make-date 2024 1 20)))  ; => 2016 5 11 (Timkat)
(ethiopic-leap-year-p 2015)                      ; => T (Pagume 6 = 2023-09-11)
```

Gold: every 1 Meskerem 1900–2100 EC, chained from the rule and anchored at the dates the Ethiopian News Agency reported for 2016 and 2017 EC (`data/tests/ethiopic-gold.sexp`, `uv run --no-project --with convertdate==2.4.0 python -I scripts/generate_ethiopic_gold.py`; convertdate's Coptic calendar as a secondary check).

### Moon's longitude

`lunar-longitude` gives the Moon's apparent geocentric ecliptic longitude in degrees at a UT moment (RD + fraction, like `solar-longitude`): Meeus, *Astronomical Algorithms* ch. 47, all of table 47.A, ΔT from `ephemeris-correction`, plus `nutation-in-longitude` (Meeus ch. 22, four terms). It is good to about 10″, enough to place the Moon in a nakshatra (13°20′) or a tithi (12° of elongation).

```lisp
(lunar-longitude (+ (date-rd (make-date 2024 1 25)) 1/24))  ; => 116.6156… (DE421: 116.6151)
(nutation-in-longitude (float (date-rd (make-date 1992 4 12)) 0d0))  ; => 0.0046…
```

Tests: Meeus example 47.a (1992-04-12 0h TD) and seven JPL DE421 values 1900–2050 (Skyfield), within 0.01°.

Conversion / festival gold (CPython, dateutil, pyluach, Kuwaiti JDN, 内閣府, HKO, IANA): `data/tests/chrono-gold.sexp`. Refresh: `uv run scripts/generate_chrono_gold.py`. See [`data/tests/CHRONO.md`](data/tests/CHRONO.md).

## Recurrence / events

Date-level `schedule` protocol: `occurrence-p`, `map-occurrences` (half-open `[from, to)`), `next-occurrence`, `previous-occurrence`. RFC 5545 RECUR is interchange (`parse-rrule` / `print-rrule`), not the DX. HOURLY / BYHOUR / BYYEARDAY / BYWEEKNO signal `unsupported-recurrence`. COUNT xor UNTIL. Malformed or out-of-range parts (COUNT / INTERVAL < 1, BYMONTH 13, BYMONTHDAY 0, bad dates, a repeated part) signal `datetime-parse-error`; repeated BY values count once. `FREQ=YEARLY;BYDAY=2FR` is the 2nd Friday of the **year** ([errata 3779](https://www.rfc-editor.org/errata/eid3779)).

`:count` without `:to` returns what was asked, and `next-occurrence` has no fixed window: a schedule ends at its own COUNT / UNTIL or after 400 years without an occurrence (× INTERVAL for a rule). Two `moment`s compare by time (the next sunrise after 14:00 is tomorrow's); with a `date` on either side the comparison is by day. `schedule-union` / `schedule-except` take `:count` without `:to`: dates merge in order, duplicates count once, excluded dates are skipped.

```lisp
(weekly :on '(:monday :wednesday) :every 2 :from d0)
(monthly :on '(:nth -1 :friday) :from d0 :count 12)
(yearly :on '(:month 11 :weekday :thursday :nth 4))   ; Thanksgiving
(yearly :on '((:month 1 :day 5) (:month 3 :day 20)))  ; 5 January and 20 March: a schedule-union
(next-occurrence (make-annual-date 2 29) (make-date 2096 3 1))  ; => 2104-02-29
(parse-rrule "FREQ=WEEKLY;BYDAY=MO,WE;INTERVAL=2" :from dtstart)
(offset-schedule (event-schedule :computus :easter-western) -2)  ; Good Friday
```

A list of `yearly` clauses that one rule cannot hold gives a `schedule-union`; `:count`, `:until` and `:setpos` signal there. RRULE dates are checked against python-dateutil (`data/tests/rrule-gold.sexp`, `uv run --no-project --with python-dateutil==2.9.0.post0 python -I scripts/generate_rrule_gold.py`).

`event-schedule` is the extension point. Specialize it, or `register-event`.

```lisp
(event-schedule +tokyo+ :sunset)
(event-schedule +tokyo+ :dawn :depression 12d0)       ; nautical
(event-schedule +jerusalem+ :jewish-sunset)
(event-schedule +mecca+ :islamic-fajr)
(event-schedule :computus :easter-western)
(next-occurrence (event-schedule +tokyo+ :sunrise) (today))
```

Solar events yield `moment`s (standard zone of the location); polar night is skipped (`occurrence-p` false). Holiday / business-day / weekend methods live on the calendar that owns the law (`cl-stack-calendars`).

## Relative ranges

`(parse-time-range string &key now zone week-start locale)` → `(values interval remainder matched-p)`.
English + ISO. `"yesterday evening, budget"` → `[17:00 yesterday, 21:00)` leftover `"budget"`.

| Part of the day | Hours |
|-----------------|-------|
| morning | 05–12 |
| midday, noon | 11–14 |
| afternoon | 12–17 |
| evening | 17–21 |
| night | 21–05 the next day |
| late-night | 00–05 |

Month-only (`July`, `in July`) is a calendar-month span; a month after `now` rolls back a year.
Bare `"may"` is not stolen from the verb — use `in May` / `last May`.

### First day of the week

`this week`, `last week` and `2 weeks ago` start on `:week-start`, else on the locale's first day of the week. `:locale` is a locale or a tag and defaults to the current locale (`locale-protocol`).

```lisp
(parse-time-range "last week" :week-start :sunday)
(parse-time-range "last week" :locale "en-US")
(weekly :on :tuesday :every 2 :locale "en-US")   ; WKST from the locale
```

- The value is the locale parameter `:first-day-of-week` (a weekday, `:sunday` or 7). [l10n-protocol](https://github.com/egao1980/l10n-protocol/issues/8) owns the name and the data; until something registers it, weeks start on Monday.
- `weekly` without `:week-start` or `:locale` stays on Monday, the RFC 5545 default: a stored rule must not change with the machine's locale.

## License

MIT
