# Release 2026.12.13 against 0.0.4

How much faster and more accurate this release is than the last published one,
0.0.4 ([#19](https://github.com/KyleHaynes/gnafr/issues/19)).

## How it was run

- Both versions were installed side by side and run on the same Queensland
  G-NAF database (3.36 million addresses), one after the other, with the match
  cache off.
- The inputs are real Queensland addresses, each with one or two writing slips
  from `address_perturb_sample()` (seed 20261213): a typo in the street or
  suburb, a shortened street type, a dropped unit word, no commas, mixed case,
  the state and postcode swapped. Every input is a different address.
- A match is right when it is the address the input was made from (or one of
  its alternative names). Each batch size is one `gnaf_match()` call.

## Speed

| Addresses | 0.0.4 | 2026.12.13 | Faster by |
|---:|---:|---:|---:|
| 1,000 | 21 s | 10 s | 2.1 times |
| 20,000 | 74 s | 21 s | 3.6 times |
| 100,000 | 271 s | 52 s | 5.2 times |

At 100,000 addresses this release matches about 1,900 a second, against 370
for 0.0.4. The 700,000-address run was left out; at this rate it would take
about 6 minutes, inside the 20-minute target and close to the 5-minute stretch
goal.

## Accuracy, 100,000 addresses

| | 0.0.4 | 2026.12.13 |
|---|---:|---:|
| Found a match | 99.37% | 99.73% |
| Found the right address | 97.53% | 99.01% |
| Accepted with no check needed | (no actions) | 80.41% |

By how each address was found:

| Route | 0.0.4 share | 0.0.4 right | 2026.12.13 share | 2026.12.13 right |
|---|---:|---:|---:|---:|
| Quick routes (exact label, exact parts, one-slip keys) | 47.3% | 99.78% | 52.5% | 99.76% |
| Full scoring | 52.0% | 96.67% | 47.2% | 98.75% |
| Nothing found | 0.6% | | 0.3% | |

More addresses now take a quick route, with no loss of accuracy there, and
full scoring is wrong less than half as often (1.3% of its answers, against
3.3%).

Of the 80,410 matches accepted with no check, 115 were not the exact record the
input came from. 113 of those are another record of the same place within
100 m (a unit and its building, or a second record of one property). One came
from the generator, whose street typo turned `2-12` into `21-2`. One is a real
miss: unit `A12` read as unit 12 ([#43](https://github.com/KyleHaynes/gnafr/issues/43)).

## Where it improved most

Right answers at 100,000 addresses, by the slips in the input (kinds with at
least 300 inputs):

| Slips | Inputs | 0.0.4 | 2026.12.13 |
|---|---:|---:|---:|
| Street typo and shortened street type | 1,673 | 94.68% | 98.27% |
| Shortened street type, dropped unit word | 573 | 95.81% | 99.30% |
| Shortened street type and street typo | 2,913 | 95.61% | 98.04% |
| Shortened street type, no commas | 2,870 | 97.46% | 99.79% |
| Mixed case, shortened street type | 2,925 | 97.74% | 99.93% |
| No commas, mixed case | 3,892 | 98.20% | 99.95% |
| Street typo, no commas | 2,870 | 93.00% | 94.91% |
| Dropped unit word, street typo | 682 | 96.92% | 97.21% |

Every kind of slip is matched right more often than in 0.0.4. The hardest is
still a street typo with the commas removed (94.9%): with no commas, a typo in
the street name can leave the parser unsure where the street ends and the
suburb begins.

The scripts are in [`dev/benchmark_release/`](../dev/benchmark_release/), in the
order `make_sample.R`, `make_piece.R` (run several at once), `combine.R`,
`run.R` once per version, then `analyse.R`. They use the test machine's paths under `C:/temp`; change those to yours.
`run.R` takes the library to load, so any two installed versions can be
compared the same way.
