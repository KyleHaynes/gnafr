# Keeping fast matches from accepting the wrong address

gnafr answers most addresses straight away from two lookup tables. The
exact-label index finds an address written exactly as G-NAF writes it. The
one-slip keys allow one gap or slip, such as a missing postcode or the wrong
street type. Those answers, and any
match scoring 95 or more, get the action **accept**, which means nobody needs
to look at them. A wrong accept is a silent false positive, so gnafr now
checks every match against what was actually written before it accepts it.
You can also check any database's lookup tables with `gnaf_check_lookups()`.

## How a confident match could be wrong

We matched two kinds of address that should never be accepted against the
Queensland database:

- **Addresses G-NAF does not have.** These come from Queensland's own address
  list (the PLI) and are written five different ways.
- **Made-up addresses.** These are real addresses with one detail changed:
  a house number, letter, unit or lot that does not exist, or the number moved
  to another street in the same suburb.

The wrong answers that were accepted fell into a few groups.

| What happened | Example | Why it looked safe |
|---|---|---|
| A number was dropped | `UNIT H47A 356 BLUNDER ROAD, DURACK` was accepted as the building's own address | The unit was never read, so the rest matched exactly |
| A unit was read as a level | `UNIT 9 71-89 ADELAIDE STREET, BRISBANE CITY` was accepted as `LEVEL 9` of the building, which has no unit 9 | Every number matched something |
| A lot was ignored | `LOT 1 NO 6 BRANCH ROAD` was accepted as `6 BRANCH ROAD`, 1 km away | The house number matched |
| A postcode you gave was changed | `670 BOYLES ROAD, YARWUN 4694` was accepted as the same address in 4680, 1 km away | One-slip keys allow one fix |
| A word was read as a street type | `72 FIG TREE` was read as `72 FIG STREET`, which is 5 km away | After reading, everything matched |
| A real street was "corrected" | `8 BURTON STREET, HARRISTOWN` was accepted as `8 BARTON STREET`. Burton Street exists but has no number 8 | One letter apart, so it looked like a typo |
| An address is in G-NAF twice | `1 SAINT BEES STREET` and `1 ST BEES STREET` in Isisford are 41 km apart | Both are read as SAINT BEES, and the fast lookup picked one |
| A label is another address's alias | `87 DROVER CRESCENT, FLAGSTONE` labels one address and is an alternative name for another 10 km away | The exact-label index only holds labels |

A later test, 100,000 Queensland addresses with typos through the app, found
four more groups ([#42](https://github.com/KyleHaynes/gnafr/issues/42)):

| What happened | Example | Why it looked safe |
|---|---|---|
| A street is spelled two ways | `172 AUTON & JOHNSON ROAD` and `172 AUTON AND JOHNSON ROAD` are 2 km apart, as are `MT. OSSA - SEAFORTH` and `MOUNT OSSA-SEAFORTH` | & and AND, and dots and hyphens, were compared as different |
| Two addresses meet only under another suburb name | `8491 COLLINSVILLE MOUNT DOUGLAS ROAD` (Collinsville) and `8491 COLLINSVILLE MT DOUGLAS ROAD` (Springlands) are 6 km apart, and both are also known as Bowen | Only each address's own record was compared |
| A lot typo was read as a house number | `LT 48 MAY STREET, WALLUMBILLA` was accepted as `48 MAY STREET`, which is lot 17 | LT was not read as LOT, so 48 looked like the house number |
| Another building | `STUART CT LOT 8 UIT 8 NICOL WAY` was accepted as `MARSHALL COURT 8 NICOL WAY` | Every number matched |

In the check against Queensland's list, a changed postcode was wrong 34 times
out of 43 when it was accepted.

## What gnafr checks before it accepts

A match that would be accepted is compared with the text as written. This
check is separate from the parser and from the lookup tables. If a check
fails, the match becomes **accept with changes** (or **review** for an address
recorded twice), and the new `action_reason` column says why in plain words.

1. **Every number is accounted for.** Every number you wrote must be in the
   address: its house number, unit, level, lot, postcode, or a number in its
   street or building name. The address may not have a house, unit or level
   number that you did not write.
   > You wrote 47, which is not part of this address.

   A unit must stay a unit, and a level a level.
   > You wrote unit 9; this address is level 9, not a unit.

   A lot must stay a lot, even typed as LT, OLT or LTO.
   > You wrote LT 48, which looks like a lot number; in this address 48 is not the lot.
2. **Nothing you supplied was changed.** This covers a postcode, suburb,
   street type, direction (North, East), unit, level, building name or state that differs from yours. It
   also covers a suburb or street name that only loosely matches.
   > The postcode you wrote, 4694, was changed to 4680.
3. **The street type was written.** If the type was read from another word
   (TREE read as STREET), the match is not accepted unseen.
   > The street type STREET is not written in your address; it was read from another word.
4. **A one-letter fix is a typo only if your spelling is not a real name.** If
   the street you wrote exists in that suburb, or the suburb you wrote exists,
   it is a different place.
   > The street you wrote, BURTON, is a real street in HARRISTOWN; this address is on BARTON.
5. **The address is not recorded twice somewhere else.** About 46,000
   Queensland addresses are written the same way as another address more than
   100 m away, in at least one of their suburb names. Usually one is spelled
   SAINT, MOUNT or & and the other ST, MT or AND, or one address's alternative
   name (another suburb or street name) is written like another address. The
   input cannot say which one is meant, so these go to **review**. This only
   happens when your address is in the suburb where the two clash.
   > G-NAF also has this address 41.3 km away (GAQLD425813169); the input cannot say which one is meant.

These checks only ever make the action more careful. The address returned,
its confidence and its match codes do not change.

Rule 5 relies on a small table, `gnaf_address_twins`, built with the one-slip
keys in about 4 seconds. On a database built before this change, gnafr finds
the twins of each matched address as it goes, which adds about 0.3 seconds to
a call and about 15 seconds to a batch of 100,000. Run
`gnaf_rebuild_det_keys(con)` once to build the table.

To turn the checks off, set `options(gnafr.accept_checks = FALSE)`.

## What is still accepted, and how often it is wrong

Filling in a part you left out is still accepted when only one address fits.
For example, gnafr adds the postcode to `10 SMITH STREET, KEPERRA`, or the
type to `68 GIBBINGS, LILYWOOD`. Holding these back would send about 38,000
correct matches in the Queensland check to a person. They are almost only
wrong when G-NAF lacks the address:

| Filled in | Accepted correctly | Accepted wrongly |
|---|---:|---:|
| Postcode | 19,114 | 15 |
| Street type | 18,808 | 37 |

For example, PLI has a `68 GIBBINGS AVENUE` in a new estate, but G-NAF only
has `68 GIBBINGS COURT`, 250 m away. Nothing in the input can tell the two
apart.

## Results on the Queensland database

The check uses 137,202 inputs for addresses G-NAF does not have, and 122,573
for addresses it does, each written several ways (`dev/benchmark_pli.R`).

| | Before | After | After #42 |
|---|---:|---:|---:|
| Addresses G-NAF lacks: wrongly accepted | 237 | 93 | 93 |
| ...of those, answered by a fast lookup | 110 | 46 | 46 |
| Addresses G-NAF has: accepted | 117,233 | 116,816 | 116,638 |
| Addresses G-NAF has: wrongly accepted | 22 | 17 | 11 |
| Addresses G-NAF has: matched to the right address | 122,133 | 122,133 | 122,133 |
| Time for all 259,775 inputs | 559 s | 520 s | 509 s |

For addresses G-NAF has, 0.35% fewer matches are accepted unseen. Each of
those now gives its reason, and none of the answers changed. For addresses G-NAF
lacks, wrong accepts fell by 61%. After the change, no accepted match has a
changed postcode, suburb or street type.

The changes for [#42](https://github.com/KyleHaynes/gnafr/issues/42) hold back
178 more matches (0.15%). All but one are addresses that another address over
100 m away can also be written as. They cut the wrong accepts for addresses
G-NAF has from 17 to 11. In the 100,000-address app test, wrong accepts fell
from 18 to 3, and those 3 were typos that spelled another real address, such
as `8 KATE STREET` for `8 KATES STREET`.

The PLI's own data accounts for some of what is still counted as wrong. The
same unit is sometimes linked to a G-NAF record 2 m away under a different
ID.

## Checking your own database

```r
con <- gnaf_connect("gnaf.duckdb", read_only = TRUE)
chk <- gnaf_check_lookups(con, n = 5000)
chk
#> -- Fast lookup checks --
#> v Exact-label index is current (25,261,168 checked)
#> v Each exact key names one address (25,261,168 checked)
#> v Exact keys name addresses that exist (25,261,168 checked)
#> v Every address's own label leads to itself (3,360,331 checked)
#> v Labels have not changed since the index was built (3,352,541 checked)
#> v One-slip keys are current (44,951,532 checked)
#> v Keys naming one address still name it alone (44,580,955 checked)
#> i Addresses recorded twice in different places
#> 45,713 address(es) share their written form with another address over
#> 100 m away (5,252 by another record of the address, 45,352 through an
#> alternative name). Matches to them are sent to review.
#> v Real addresses come back as themselves (14,951 checked)
#> v Made-up addresses are never accepted (14,920 checked)
#> v Nothing found that would be accepted wrongly.
chk$problems$made_up   # examples, for any check that found something
```

The table checks read every row. They catch tables that no longer fit the
data, including edits that leave the number of rows the same. An edit like
that could make a key that used to name one address now fit two. The matching
checks take a sample (`n = 2000` by default). Each sampled address is written
as its label, without its postcode and without its street type. Then made-up
addresses are written from it.

The check has already found a wrong accept. A run with `n = 5000` caught
`UNIT 9 71-89 ADELAIDE STREET` accepted as `LEVEL 9`. A run with 1,000 had
missed it. The rule that a unit must stay a unit was added because of that run.

On the Queensland database, the whole check with `n = 5000` (about 30,000
inputs) takes about 2 minutes. If a table check fails, rebuild with
`gnaf_rebuild_exact_index(con)` or `gnaf_rebuild_det_keys(con)`.

Issue: [#39](https://github.com/KyleHaynes/gnafr/issues/39).
