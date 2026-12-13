# How G-NAF labels and parsed address fields relate

`gnaf_build_db()` loads the **G-NAF Standard** PSV files. It takes structured
fields from tables such as `ADDRESS_DETAIL`, `STREET_LOCALITY` and `LOCALITY`.
The loader composes `address_label` from those fields. `address_parse()`
interprets free-form input for matching and inspection. The exact-label
lookup can resolve some inputs before the parser runs.

See the [database build](../R/db.R), [PSV loader](../R/gnaf_load_psv.R) and
[lookup guide](../reports/DETERMINISTIC_LOOKUPS.md).

## What a label can tell you

Run these examples with `address_parse()` to see how the input fields are
interpreted.

| Label | Parsed fields |
| --- | --- |
| `UNIT 5 12 SMITH STREET, KEPERRA QLD 4054` | Unit 5, street number 12 |
| `APT 210 100 EDWARD STREET, BRISBANE CITY QLD 4000` | Apartment 210, street number 100 |
| `L 3 100 EDWARD STREET, BRISBANE CITY QLD 4000` | Level 3, street number 100 |
| `12–14 SMITH STREET, KEPERRA QLD 4054` | Number range from 12 to 14 |
| `LOT 7 SMITH STREET, KEPERRA QLD 4054` | Lot 7 |

Comparing a parsed label with the stored columns requires some care:

| Field | What differs |
| --- | --- |
| Street and locality names | With `normalize = TRUE`, the parser expands names such as `ST PAULS` to `SAINT PAULS`. Set `normalize = FALSE` to compare the names without those expansions. Structural repairs and street-type recognition still run. |
| Dwelling and level types | The PSV loader stores source codes in `flat_type` and `level_type` and writes canonical names into labels. Older databases may also have codes such as `APT`, `SE` or `L` in the label. The parser reads either form. |
| Street number suffixes | `number_first` is an integer. The initial suffix in `12A` survives in the label and appears as `in_number_suffix` when parsed. |
| Lots | The loader prints `LOT n` when a record lacks a street number. When both fields are present, read the stored `lot_number` directly. |
| Missing street type | A source row can store a name like `THE POINT CIRCUIT` with an empty type. Parsing can split it into `THE POINT` and `CIRCUIT`. The street-type index supplies an effective split for matching. |
| Street-only rows | A derived street-only record has no house number. Keep those rows separate when evaluating whether the parser recovered an address number. |

The parser and loader share dictionaries for street type, flat type and level
type. When the exact-label lookup answers a match, gnafr fills the input-shaped
fields from the matched record and derives details such as the number suffix
from its label. See the [parser](../R/parse.R) and
[exact-label lookup](../R/exact_index.R).

## Checking parser behaviour

Use the stored fields as the reference and compare the components that apply
to the case you are checking. Canonical G-NAF labels measure how well the
parser reads official formatting. To measure how it handles everyday
variations, also use verified examples or generated perturbations. See the
[parser benchmark](bench_parse.R), [edge-case benchmark](benchmark_edge_cases.R)
and [address simulator](../R/simulate.R).

When sampling for unit-level evaluation, keep
`collapse_same_coordinates = FALSE` (the default). Turning it on removes
secondaries whose coordinates equal their linked primary.
