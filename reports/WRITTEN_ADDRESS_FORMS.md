# Written address formats: 13 December 2026

This pass investigated 59 synthetic ways of writing Australian addresses,
saved in [the format corpus](../dev/address_format_corpus.csv). The purpose is
to find structural parsing errors; the fictional addresses are not a verified
production accuracy dataset. The released package version remains 2026.12.13;
the changes are recorded as unreleased.

## Confirmed repairs

| Written form | Recovered evidence |
|---|---|
| `25 Smith St, Unit 3, Keperra QLD 4054` | Unit 3, house 25, street Smith |
| `25 Smith St Unit 3, Keperra QLD 4054` | Same components without the first comma |
| `25 Smith St, Keperra QLD 4054, Unit 3` | Same components with the unit in a final field |
| `Unit 3 @ 25 Smith St` / `of 25` / `at 25` | Explicit unit and house number, rather than `AT 25 SMITH` as a street |
| `2nd Floor, Unit 3, 25 Smith St` | Floor 2, unit 3 and house 25 remain separate |
| `Unit 3, 2nd Floor, 25 Smith St` | Same floor when the unit precedes it |
| `First Floor` / `Second Floor` | Numbered floors 1 and 2, in explicit floor context |
| `Ground Floor, Unit 3, 25 Smith St` | Ground floor identifier G; unit 3 and house 25 retained |
| `Lower Ground, Unit 3, 25 Smith St` | Lower ground identifier LG |
| `Basement, Unit 3, 25 Smith St` | Basement identifier B |
| `Level No. 2` / `Level: 2` | Level 2 rather than level NO or a missing level |
| `Lot No. 7` / `Lot: 7` / `Lot #7` / `Lot number 7` | Lot 7, without inventing a house number |

Repairs require explicit labels and contextual evidence. Moving a unit before
the street requires a number and known street type; moving a final unit field
requires a complete state/postcode pair. Existing conflicting unit labels are
not silently merged. Floor words inside street names are left alone by this
repair. Hyphenated numbers keep their existing interval interpretation.
Input text, missing inputs, duplicates and input ordering are preserved.

This work is isolated in `R/parse_written_forms.R`; simultaneous work on
letter-prefixed unit identifiers is separate and is not attributed to this pass.
The cache algorithm version is incremented so older parsing results are not reused.

## Validation and speed

The focused run passed 629 assertions across parser, existing edge-case,
cache and new-format tests. End-to-end fixtures distinguish competing units,
floors and lots, rather than checking parser fields alone.

The existing [edge-case benchmark](../dev/benchmark_edge_cases.R) now generates
six additional categories: units after the street, units after geography,
unit-at-sign notation, unit-of-house notation, ordinal floors and decorated
level numbers. They retain the original reference PID as the round-trip target.
The category generator was checked against a synthetic unit/floor fixture.

The ordinary-address fast path performs one extra scan. The final interleaved
local comparison on 20,000 synthetic addresses (10,000 plain, 10,000 unit/level),
after warm-up, took 1.35, 1.41 and 1.38 seconds with these repairs enabled,
versus 1.39, 1.36 and 1.32 seconds with only this helper disabled. The median
difference was 0.02 seconds, about 1.5%, with overlapping timing ranges.
This is parser-only timing on one shared machine, not a production performance
guarantee or an end-to-end matcher benchmark.

A read-only round-trip check against `2026_12_12d_test.duckdb`, with match-cache
writes disabled, recovered the exact original PID for all 623 inputs:

| Category | Inputs | Exact original PID |
|---|---:|---:|
| Unmodified labels | 211 | 211 |
| Unit after street | 87 | 87 |
| Unit after geography | 87 | 87 |
| Unit with `@` | 87 | 87 |
| Unit with `of` | 87 | 87 |
| Numeric ordinal floor | 32 | 32 |
| Decorated level number | 32 | 32 |

The sample used seed 13, 180 records from `edge_case_sample()` and up to 32
additional records with numeric LEVEL/FLOOR identifiers (one overlap). It
includes villas, kiosks and offices, which exposed gaps in a first draft limited
to common residential unit words. Repairs now use the shared unit dictionary.
The current working tree took 13.83 seconds for this check. These are derived
address variants with known source PIDs, not independently verified user inputs.
The optional malformed-input baseline was stopped during slow fallback searches;
no completed before/after match-rate comparison is claimed.

## Further formats worth investigating

- `LG02/25 Smith St`: preserve the whole identifier and do not assume which
  part describes a floor. Single-letter prefixes have separate work underway.
- `Unit 3 A, 25 Smith St`: the spaced letter may be part of the unit identifier;
  check against the reference rather than dropping it or moving it to the street.
- `L2 U3 25 Smith St`: compact levels need a guarded rule distinguishing a
  level from a building identifier.
- `25 Smith Street (Unit 3)` and `Unit 3 (25 Smith Street)`: parentheses need
  structural handling that also preserves legitimate building/property names.
- `Lot 7 on RP12345, 25 Smith St`: distinguish plan identifiers from house
  numbers; do not discard a supplied lot/plan disagreement.
- `(Australia)`, `AU`, or a country field before the postcode: extend the
  geography layout rules without treating foreign addresses as Australian.
- HTML line breaks and curly apostrophes: normalise known formatting without
  stripping arbitrary tags or changing legitimate names.
- `Suite 3, Building A, 25 Smith St`: retain the building while locating the street.
- Rear addresses, intersections, PO boxes, RMB and multiple street names:
  classify the requested location or route to review, rather than manufacture
  a unique physical-address match.

`3-25 Smith St` remains ambiguous. It can describe a range; it is not safely
equivalent to `3/25 Smith St` without additional evidence. Missing unit or level
information can also leave several genuine addresses at one coordinate.

## Research basis

[Australia Post's addressing guidance](https://auspost.com.au/content/dam/auspost_corp/media/documents/Barcode_hints_tips.pdf)
distinguishes slash notation for units from a dash. The
[ABS geocoding guidance](https://www.abs.gov.au/statistics/statistical-geography/statistical-spatial-framework-ssf/statistical-spatial-framework-guidance-material/ssf-guidance-material-geocoding-unit-record-data-using-address-and-location)
describes rural property names, lot descriptions, alternate corner addresses,
and the need to preserve address components. A
[council's published examples](https://www.goulburn.nsw.gov.au/Development/Property-Information)
include identifiers such as LG02/5. These sources motivate the cases; they do
not establish that every informal notation has a unique interpretation.
