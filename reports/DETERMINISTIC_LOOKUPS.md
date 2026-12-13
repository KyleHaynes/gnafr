# Fast address lookups in gnafr

gnafr builds two lookup tables in DuckDB from the addresses you load. The first
looks up the text as written. The second looks up individual address parts
after parsing. They give `gnaf_match()` a way to answer a unique match without
searching for similar spellings across the address database.

## What the tables contain

### Exact written labels

`gnaf_exact_index` stores three columns: a text key, the ID of the G-NAF
address it names, and a code for the variations used to make that key. It uses
the official labels of principal records, including separate dwelling
addresses. The same normalisation runs on the stored label and the input:
case, commas, semicolons, full stops and whitespace are standardised.

With `variants = TRUE` (the default), the build also generates common
ways of writing the label. For example, `UNIT 50 11 ROLLESTON STREET, KEPERRA
QLD 4054` has a key for `U50 11 ROLLESTON ST KEPERRA 4054`. The build can
shorten the street type, shorten the leading dwelling or level word, join a
unit or apartment word to its number, convert a leading dwelling to slash
notation, and omit the state while keeping the postcode. The combinations are
limited to the forms supported by the index. The example produces 20 keys.

If two G-NAF IDs claim the same key through any combination of forms, the
build drops that key. This also applies when one person's abbreviated address
is another address's original label. On a hit, the matcher fetches the G-NAF
row and can skip parsing and candidate scoring. With `normalize = FALSE`,
only original-label keys are used.

### Parsed address parts

`gnaf_det_keys` starts with the address number and suffix, any range end, flat
and level identifiers, the lot identifier for a lot-only address, the street
name, type and direction, and the locality and postcode. DuckDB hashes these
normalised fields into a 64-bit key. The build groups identical keys and
records how many distinct addresses each names. It stores the address ID and,
where applicable, the alias row ID for a unique key. For this count, aliases
fold into their principal address. Separate dwellings keep their own IDs.
Rows added only to represent a street are excluded.

| Key | Parts omitted | Typical use |
| --- | --- | --- |
| Full | None | The parsed parts agree |
| Postcode | Postcode | The postcode is missing or mistyped |
| Locality | Locality | The locality is missing or mistyped |
| Street type | Street type | The street type is missing, or a word such as `RISE` belongs to the street name |

A supplied state can resolve a tie between states. The build writes extra
rows only for keys that are ambiguous across the whole database and identify
one address within a particular state. A key with any record of unknown state
gets no such row. Without a supplied state, the lookup uses the original
across-database count. An address still has to be unique within the supplied
state.

For a unique hit, the matcher fetches the row and recomputes its normalised
key string. The strings must agree, so the numerical hash alone cannot
confirm a match. The supplied state must agree and the applicable keys must
identify the same address. The locality and street type corrections also have
[checks against real streets and suburb boundaries](SUBURB_AND_STREET_TYPE_FIXES.md).
Inputs that fail these checks continue through the regular matcher. A
deterministic match still receives confidence and review flags. For example,
[a lot-only match can still require a check](LOT_ONLY_ADDRESSES.md).

Both lookups are designed to return one address. Requests for several
candidates or searches with competing custom address records go through
candidate retrieval.

## How large are they?

The December 2026 Queensland test database had **3,360,331 principal rows**
and **13,859,469 address rows excluding street-only rows**. The lookups were
rebuilt against the same source rows using DuckDB v2.0.0, four threads and a
5 GB DuckDB memory setting.

| Table | Stored keys after rebuild | DuckDB data blocks |
| --- | ---: | ---: |
| Exact written labels | 25,261,168 | 582.25 MiB |
| Parsed address parts | 44,951,532 | 985.50 MiB |
| Both | 70,212,700 | 1,567.75 MiB |

The exact-label table previously held 19,618,418 keys in this database. The
5,642,750 additional compact dwelling keys used about 131 MiB more. The
component table's 44,951,532 rows include 370,577 keys marked ambiguous. It
had zero additional state-specific rows because the source only covered
Queensland. The interstate counts depend on the states and address sources
loaded together. A national build has its own counts.

The measurements count each distinct persistent DuckDB block referenced by a
table after a checkpoint and multiply by the 256 KiB block size. They describe
disk space used by the table data, excluding the source address tables, build
scratch space and database metadata. The exact and component rebuilds took
about 64 and 28 seconds respectively in this run.

## Checking or rebuilding your database

`gnaf_load()` and `gnaf_load_psv()` build the tables automatically. To update an
existing database in place, open a writable connection and run both rebuilds.
Each function returns its row count invisibly. If you originally built the
exact index with `variants = FALSE`, pass it again to keep the smaller
labels-only index.

```r
con <- gnaf_connect("gnaf.duckdb")
gnaf_rebuild_exact_index(con)
gnaf_rebuild_det_keys(con)
```

You can inspect the build versions and counts with SQL through DBI.

```r
DBI::dbGetQuery(con, "SELECT * FROM gnaf_exact_index_meta")
DBI::dbGetQuery(con, "SELECT * FROM gnaf_det_keys_meta")
DBI::dbGetQuery(con, "
  SELECT kind, count(*) AS keys,
         count(*) FILTER (WHERE n_principal > 1) AS ambiguous,
         count(*) FILTER (WHERE state_scope IS NOT NULL) AS state_specific
  FROM gnaf_det_keys
  GROUP BY kind
  ORDER BY kind
")
gnaf_disconnect(con)
```

The matcher ignores missing or incompatible lookup tables and continues
matching. It checks the build version and source row count, and checks the
DuckDB version for the hashed table. Rebuild both after editing
`gnaf_addresses` directly, including edits that keep its row count the same.

## Address formats reviewed

| How someone writes it | How gnafr reads it |
| --- | --- |
| `25 Smith St; Keperra; Q.L.D. 4054` | Delimiters mark address fields and the dotted state becomes QLD |
| Street, suburb/postcode and country on separate lines | Line breaks mark fields. A final Australia or AUS is recognised after a postcode, including when the state follows the postcode |
| `Keperra QLD4054` or `Keperra 4054QLD` | A complete state code is split from the postcode |
| `APT3 25 Smith St` or `APARTMENT3A/25 Smith St` | A leading dwelling marker and its identifier are split when followed by a separate street number |
| `5 Twin Lane, Ashgrove QLD` with the same address in NSW | The supplied state is used if it identifies a single address |

In the Queensland database, 295 of 300 sampled plain labels parsed with all
tested fields correct on both versions. Each of five rewrites (semicolon,
dotted state, joined state and postcode, multiline country, and postcode
before state with country) went from 0 to 295 out of 300. A separate sample
of 300 dwelling labels with the dwelling word joined to its number went from
0 to 296. The check compared parsed fields with the recorded street number,
street name and type, suburb, state and postcode, and the dwelling type
and number where applicable. These are controlled rewrites of G-NAF labels,
so the counts measure field extraction for these formats.

In a separate end-to-end check against the rebuilt database, all 300 sampled
unit labels rewritten as `U<number>` used the exact-label index and
`gnaf_match()` returned all 300 original G-NAF IDs.

The existing parser already handled forms such as `Unit No. 3`, `Unit #3`,
`Unit 3/25` and `25/B`. Missing or duplicated street numbers, lines with a
foreign country, and postal delivery formats such as PO boxes still require
their own handling. Guessing a street number, dwelling, or street direction
can move a match to a different property and is outside the lookup expansion.
