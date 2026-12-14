# Boundary layers: speed and counts (#58, #57 step 5)

Measured 2026-12-14 on the home computer. Unreleased work on `development`.
Layers come from the catalogue (`inst/extdata/boundary_layers.csv`), read
from the files downloaded on 14 December 2026. The address points are every
Queensland G-NAF row in `gnaf_only.duckdb` (13,980,527 rows, 2,413,727
distinct points), copied into a separate database so the lookup itself was
not changed.

## Reading the catalogue layers

All 32 layers read with `gnaf_boundary_read()` give the number of areas the
publisher lists (after leaving out the ABS rows with no shape), with no
missing or repeated codes. School catchment codes come out of the HTML in
`Description` (`0379`, `B059`), the council divisions get a council-and-
division code, and police regions are read from the shapefile inside their
zip. Invalid polygons mended: primary catchments 4, junior secondary 6,
senior secondary 3, Primary Health Networks 4, federal electorates 1, council
divisions 4. Reading takes 0.1 to 6 s a layer (SA1 is the slowest).

## Giving every address its areas

`gnaf_add_boundary()`, one run each, 250,000 points at a time, 10 m edge band:

| Layer | Areas | Points in an area | In two or more | Within 10 m of an edge | In none | Time |
|---|---:|---:|---:|---:|---:|---:|
| `lga_2026` | 78 | 2,413,479 | 0 | 444 | 248 | 51.8 s |
| `primary_catchments_2026` | 1,032 | 2,404,249 | 0 | 12,698 | 9,478 | 60.5 s |
| `sa1_2026` | 12,851 | 2,413,479 | 23 | 21,240 | 248 | 94.4 s |

The first version measured the distance from every point to the boundary
lines. It had not finished the first layer (LGA) after 25 minutes, because
each LGA boundary has thousands of vertices. The version kept shrinks and
grows each area by 10 m once, then uses only point-in-area tests: a point in
an area but not in its shrunk copy is near an edge, and a point in no area but
in a grown copy is near the outside of one.

The 2026 primary catchments do not overlap anywhere in this download, so no
address is in two. The 23 SA1 points in two areas lie exactly on a shared
boundary.

## Cost when matching and reviewing

Median of three after a warm-up, 20,000 random G-NAF address IDs:

| Step | Time |
|---|---:|
| Joining three layers onto 20,000 matches (`gnaf_join_geographies()`) | 1.53 s (about 0.5 s a layer) |
| The areas of one record's 5 candidates, three layers (Review) | 1.3 s unsorted; 0.05 s sorted |
| The map's areas in view, SA1 | 0.01 s |

The area tables are now stored sorted by address ID, which is what makes
the Review lookup fast. The join cost is the existing geography join
scanning each layer's table (one row per address, 14 million). It is a fixed
cost per batch, so it matters most for small batches: about +5% a layer on
20,000 addresses (10.5 s to match), less on bigger ones. Matching without
layers is unchanged. Logged for follow-up as [#70](https://github.com/KyleHaynes/gnafr/issues/70).

## Review filters by boundary

Measured 2026-12-14 on a 20,000-row project (random G-NAF labels, the
`bench57` sample) geocoded with LGA, primary catchments and SA1 2026 against
a copy of the full Queensland lookup with those layers added. Five runs after
a warm-up, medians; Windows timer steps are 0.01 s:

| Query | Time |
|---|---:|
| Quick counts before (tied, close, no match, street only) | under 0.01 s |
| Quick counts now, with "cross a boundary" | 0.02 s |
| Queue: to review | 0.02 s |
| Queue: crosses a boundary | 0.01 s |
| Queue: rows in one catchment | 0.02 s |
| Export with three layers | 0.08 s |

The counts run on each queue refresh, so the new one adds about 0.02 s per
decision. Geocoding the project with three layers took 23.95 s in one run,
against 22.61 s without layers in the `bench57` runs. That gap is the join cost
above ([#70](https://github.com/KyleHaynes/gnafr/issues/70)), but it is one
run against a different database copy, so treat it as a rough figure.

Of the 1,546 rows that needed a review, 254 were ties or close calls whose
candidates fall in different areas of at least one of the three layers.
