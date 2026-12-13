# Self-test: official addresses back to themselves

Every address in the database already has a known label and known parts. So
the simplest test of the parser and the matcher is to hand them the official
labels and see whether the right parts, and the right address, come back
([#21](https://github.com/KyleHaynes/gnafr/issues/21)).

```sh
Rscript dev/selftest_official.R C:/temp/gnaf.duckdb 100000 20261213 C:/temp/selftest
```

The script samples addresses, parses each label, compares every part with the
official one, matches each label back, and writes every failure to CSV.

## Results, 13 December 2026

100,000 Queensland addresses (G-NAF and the PLI), sampled with seed 20261213.
Parsing took 7 seconds and matching 41 seconds.

| | Share |
|---|---:|
| Labels parsed exactly right | 99.56% |
| Labels that came back as themselves | 99.68% |
| Accepted unseen as a different address | **0** |

Of the 322 labels that did not come back as themselves, 160 came back as
another record of the same place, within 100 m (a unit and its building, or a
second record of one property), and 56 found nothing. The other 106 came back
as a different address, and every one was sent for a check: 99 to review and
7 to accept with changes.

### Parsing, by kind of address

| Kind of address | Addresses | Parsed right | Came back |
|---|---:|---:|---:|
| Every address | 100,000 | 99.56% | 99.68% |
| Multi-word suburb | 37,514 | 99.58% | 99.68% |
| Hyphenated street | 816 | 99.63% | 96.69% |
| Street named after a street type | 6,357 | 96.48% | 99.73% |
| Number with a letter | 3,232 | 99.63% | 99.60% |
| Range (12-14) | 6,705 | 99.70% | 99.76% |
| Lot without a number | 5,936 | 99.04% | 98.67% |
| Unit or flat | 29,177 | 99.42% | 99.68% |
| Level | 389 | 99.23% | 99.23% |
| Building name | 9,363 | 97.75% | 99.23% |

The comparison treats spellings the matcher treats as the same as the same:
`MT` and `MOUNT`, `E` and `EAST`, `&` and `AND`, and spacing around a hyphen.
A unit type or building name that G-NAF keeps but leaves out of the label is
not counted, because it cannot be read from the label.

## What is left

These patterns account for most of the parsing failures
([#43](https://github.com/KyleHaynes/gnafr/issues/43)):

- **Unit numbers that start with a letter.** `AVEO UNIT B407 469 SANDGATE
  ROAD` is read as unit 407. These are the 7 held back as accept with
  changes: the checks before accepting see that B407 is not 407.
- **Street names that end in a street-type word**, where G-NAF has no type:
  `THE LANES BOULEVARD`, `THE DARLING AVENUE`, `LEGACY WAY TUNNEL`. The
  matcher still finds 99.7% of them, because it also tries the last word as
  part of the name.
- **A real word read as a misspelt street type:** `VIA ROMA` is read as `VIA
  ROAD`.
- **A lot inside a building name:** `LOT 16 PARK AVENUE 22 CRYSTAL REEF DRIVE`.

Run the script after any change to the parser, and add each failure you fix
as a test.
