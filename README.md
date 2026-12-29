# sml-ical

[![CI](https://github.com/sjqtentacles/sml-ical/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-ical/actions/workflows/ci.yml)

iCalendar (RFC 5545) **VEVENT** parsing and recurrence-rule expansion for
Standard ML. Parses the core date/recurrence/summary fields of an event and
expands its `RRULE` into concrete occurrence dates using real calendar
arithmetic (leap years, month lengths).

## API

```sml
type vevent = { dtstart : string, rrule : string option, summary : string }

Ical.parseVEvent text           (* DTSTART / RRULE / SUMMARY of the first VEVENT *)
Ical.expandRRuleCount ev n      (* first n occurrence DTSTART values *)
```

`expandRRuleCount` supports `FREQ = DAILY | WEEKLY | MONTHLY | YEARLY` with an
optional `INTERVAL`, `COUNT` and `UNTIL`. Occurrence 0 is `DTSTART` itself; with no `RRULE` the
singleton `[DTSTART]` is returned. Dates are produced as `YYYYMMDD` strings with
correct rollover:

```sml
val ev = Ical.parseVEvent "DTSTART:20240228\nRRULE:FREQ=DAILY"
Ical.expandRRuleCount ev 3   (* ["20240228","20240229","20240301"] — 2024 is a leap year *)
```

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
parses a VEVENT block and expands MONTHLY, WEEKLY, and RRULE-less recurrences
(output is byte-identical under MLton and
Poly/ML):

```
Parse a VEVENT block:
  dtstart = 20240229T090000Z
  summary = Monthly sync
  rrule   = FREQ=MONTHLY

MONTHLY recurrence, 5 occurrences:
  20240229T090000Z
  20240329T090000Z
  20240429T090000Z
  20240529T090000Z
  20240629T090000Z

WEEKLY with INTERVAL=2, 4 occurrences:
  20240101T000000Z
  20240115T000000Z
  20240129T000000Z
  20240212T000000Z

No RRULE (singleton):
  20240615T120000Z
```

## Scope and limitations

- Recurrence covers `FREQ`, `INTERVAL`, `COUNT` and `UNTIL`. `BY*` parts
  are **not** evaluated. Those that only repeat what `DTSTART` fixes are
  accepted: `BYDAY` with its weekday under `WEEKLY`, `BYMONTHDAY` with its day
  under `MONTHLY`, and `BYMONTH`, alone or with `BYMONTHDAY`, under
  `YEARLY`. Any other `BY*` part raises `Fail`, as does a rule
  with no `FREQ`.
- Dates are treated as `YYYYMMDD` (date-only). Times, time zones (`TZID`),
  and `DTEND`/`DURATION` are not modelled. In particular `UNTIL` is compared
  with `DTSTART` as written: with a local `DTSTART` and a UTC `UNTIL`, an
  occurrence within the zone's offset of the limit may be misjudged.
- Occurrences past year 9999 raise `Fail`.
- Property names, rule part names and rule values are matched in any case, as
  RFC 5545 requires.
- `MONTHLY`/`YEARLY` skip months and years without `DTSTART`'s day, as RFC 5545
  section 3.3.10 requires: after Jan 31 comes Mar 31, and after Feb 29 the next
  leap day.
- Single-event parsing: only the first `VEVENT` of the input is read (the
  whole input if it has none), and folding of long lines is out of scope.
- Numeric fields (the `DTSTART` date components and `RRULE` `INTERVAL`) are
  parsed with a bounded 32-bit check, so an oversized untrusted value can never
  raise `Overflow`. This keeps output identical across MLton (32-bit `int`) and
  Poly/ML (63-bit `int`): an out-of-range `INTERVAL` steps past year 9999, so
  a second occurrence raises `Fail`, and a malformed `DTSTART`, or an `INTERVAL` that is zero or not a
  plain decimal, raises the documented `Fail`, never `Overflow` or `Subscript`.

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-ical
smlpkg sync
```

Reference from your `.mlb`:

```
lib/github.com/sjqtentacles/sml-ical/ical.mlb
```

## Building and testing

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make clean
```

## Project layout

```
sml.pkg
Makefile
lib/github.com/sjqtentacles/sml-ical/
  ical.sig
  ical.sml     VEVENT parse + RRULE date arithmetic
  ical.mlb
test/
  test.sml     parse, DAILY/WEEKLY/MONTHLY/YEARLY, leap-year rollover, clamping
```

## License

MIT. See [LICENSE](LICENSE).
