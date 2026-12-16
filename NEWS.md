# gnafr (unreleased)

## Documentation

- The README now explains the current match scores and points to this file
  for release notes. The setup guides use the full G-NAF Standard download.
  ([#67](https://github.com/KyleHaynes/gnafr/issues/67))

## Geocoder app

- Starting the app with a database (`gnaf_app(db_path = ...)`, as the quick
  start does) opens it again. Before, it started with no database and you had
  to press Open. ([#62](https://github.com/KyleHaynes/gnafr/issues/62))
- Running batches in the background can now be switched on or off on the
  Settings page, where you can also set how many addresses are matched at a
  time, with tips on speed, progress and your computer's limits.
  ([#65](https://github.com/KyleHaynes/gnafr/issues/65))
- The Batch page now opens ready for a CSV file. Pasting addresses is one
  click away. ([#53](https://github.com/KyleHaynes/gnafr/issues/53))
- Pressing Match addresses, Search, Build or Add the PLI now shows straight
  away that the button was pressed, and it can't be pressed twice. A batch also
  says what it is doing while you wait. ([#54](https://github.com/KyleHaynes/gnafr/issues/54))
- In an opened Batch result, and in the other small tables, the headings now
  line up with their columns. ([#59](https://github.com/KyleHaynes/gnafr/issues/59))
- Batch now takes RDS files as well as CSV. It shows the file's first rows so
  you can check it was read correctly, and you pick the address column (and
  an ID column) yourself. Your pick is remembered for files with the same
  columns. A new download gives your whole file back, in its own order, with
  the best match added in columns starting `gnafr_`, as CSV, RDS or Parquet.
  ([#56](https://github.com/KyleHaynes/gnafr/issues/56))
- A new **Review** page takes a file from start to finish: geocode it, go
  through the addresses that need a look one at a time with the candidates on
  a map, and export your rows with every decision. It saves as you go, so you
  can stop and pick up where you left off; in R, see `?gnaf_project`.
  ([#57](https://github.com/KyleHaynes/gnafr/issues/57))
- On the Review page you can now filter to ties and close calls, put rows with
  the same problem together, and apply one decision to all the rows like it
  in one step (one Undo takes it back). The map can show every row the filter
  shows, and filters can be saved.
  ([#57](https://github.com/KyleHaynes/gnafr/issues/57))
- When a row finds nothing or the wrong thing, you can fix the address and
  search again, look up a G-NAF ID, list nearby house numbers or the same
  street in other suburbs, or click the map to place it by hand. **Geocode
  again** re-matches every row nobody has decided, for example after building
  a newer lookup. ([#57](https://github.com/KyleHaynes/gnafr/issues/57))
- A row you placed by hand can be added to the lookup as a custom address,
  after you check its parts, so the same address matches next time.
  ([#57](https://github.com/KyleHaynes/gnafr/issues/57))
- The results tables now show the **raw input**, your address exactly as it was
  written, in its own column: in the threshold filter (the app and its web
  page) and on the Batch page. You can show other columns next to it, in the
  order you like. If you saved your own Batch columns, add Raw input under
  Options. ([#73](https://github.com/KyleHaynes/gnafr/issues/73))
- A Browse button under Open a lookup finds the database file for you.
  ([#74](https://github.com/KyleHaynes/gnafr/issues/74))
- Picking two or more extra columns in the threshold filter no longer makes its
  tables disappear. ([#73](https://github.com/KyleHaynes/gnafr/issues/73))

## Boundary layers

- The Database page lists 32 Queensland boundary layers (SA1 to SA4, council
  areas, school catchments, electorates, police and health regions and more),
  with their publisher and licence. Pick some to download and add, or add a
  boundary file of your own. ([#25](https://github.com/KyleHaynes/gnafr/issues/25), [#58](https://github.com/KyleHaynes/gnafr/issues/58))
- Once a layer is added, matches can carry each address's area, with a note
  when it is uncertain: near a boundary, in two overlapping areas, or a tie
  whose candidates fall in different areas. Batch counts these per layer.
  ([#58](https://github.com/KyleHaynes/gnafr/issues/58))
- On the Review page you can draw layers on the map, see each candidate's
  areas, and see whether a tie crosses a boundary, so you know when it matters
  which one you pick. You can also show only those ties, or only the rows in
  the areas you pick. ([#58](https://github.com/KyleHaynes/gnafr/issues/58))

## Speed

- Addresses without a postcode now match about 4 times faster. Rows with only
  a state or suburb, such as `BRISBANE QLD`, no longer hold up a batch: a few
  of them could take many minutes. The answers are the same.
  ([#72](https://github.com/KyleHaynes/gnafr/issues/72))
- For addresses without a postcode, the geocoder searches each street once
  per state. In a 3,000-address test with street typos,
  the median fell from 16.61 to 14.10 seconds with the same matches.
  ([#72](https://github.com/KyleHaynes/gnafr/issues/72))

## Reading addresses

- A suburb written with `EST` for East, West, Nest or Estate, such as
  `BURPENGARY EST`, `CROWS EST` or `RAILWAY EST`, now finds the right suburb.
  Before, it usually found nothing. When two suburbs fit, the address goes to
  review. ([#66](https://github.com/KyleHaynes/gnafr/issues/66))
- The geocoder can read a trailing suburb initial such as `BURPENGARY E` as
  `BURPENGARY EAST` when the street and house number fit the postcode or state.
  ([#68](https://github.com/KyleHaynes/gnafr/issues/68))
- A lot and plan written with a slash, such as `Lot 7/SP12345`, stay separate
  from the street. The geocoder sends the match to review when it cannot
  verify the lot and plan.
  ([#49](https://github.com/KyleHaynes/gnafr/issues/49))
- A copied slash (`3／25`) or a backslash (`3\25`) between a unit and house
  number now keeps the unit when matching the address.
  ([#49](https://github.com/KyleHaynes/gnafr/issues/49))

# gnafr 2026.12.13.02

## Geocoder app

- The app now asks when it opens whether you are doing real work or testing
  the geocoder. Testing never uses or fills the match cache, so every address
  is worked out from scratch and test addresses are not left behind for real
  work. The Database page can also remove only the matches remembered since
  the app was opened. ([#47](https://github.com/KyleHaynes/gnafr/issues/47))

## Reading addresses

- A unit in brackets (`25 Smith St (Unit 3)`), a spaced unit letter
  (`Unit 3 A`), a building between the unit and the street (`Suite 3,
  Building A, 25 Smith St`) and compact levels (`L2 U3 25 Smith St`) are read
  correctly. ([#49](https://github.com/KyleHaynes/gnafr/issues/49))
- Addresses copied from web pages (`<br>`), with `Australia` or `AU` added,
  or with a plan number after the lot (`Lot 7 RP12345 Smith Rd`) are read
  correctly. ([#49](https://github.com/KyleHaynes/gnafr/issues/49))
- A corner, two addresses (`25 & 27 Smith St`) or the rear of a property now
  go to review instead of being accepted as one address. ([#49](https://github.com/KyleHaynes/gnafr/issues/49))

# gnafr 2026.12.13.01

## Reading addresses

- Unit numbers that start with a letter, such as `B407`, `A12` or `LG02`, keep
  their letters. Before, the letters were dropped or put in the building name,
  so the wrong unit could be matched. A `U` in front still means unit, so `U5`
  is unit 5. ([#43](https://github.com/KyleHaynes/gnafr/issues/43))
- Addresses with the unit after the street, or written as `Unit 3 at 25`, keep
  the unit and house number separate. Floors such as `2nd Floor`, `Second
  Floor` and `Ground Floor`, and lot labels such as `Lot No. 7`, are also read
  correctly. ([#17](https://github.com/KyleHaynes/gnafr/issues/17))
- A street name that ends in a real word close to a street type, such as
  `VIA ROMA` or `EAST STREET EXTENDED`, is no longer read as a misspelt type
  when a comma follows it. ([#43](https://github.com/KyleHaynes/gnafr/issues/43))
- A lot written as a whole old address in a building name, such as
  `LOT 16 PARK AVENUE 22 CRYSTAL REEF DRIVE`, stays in the building name, and
  a number inside a word such as `SP215795` is no longer the house number. ([#43](https://github.com/KyleHaynes/gnafr/issues/43))

## Safer accepts

- A street you wrote that is real in that suburb is no longer swapped for a
  similar one without a check: `12 Mary Street, Brisbane City` now goes to
  review instead of being accepted as 12 May Street. ([#46](https://github.com/KyleHaynes/gnafr/issues/46))
- A unit or lot-on-plan you wrote must agree with the answer in full, letters
  and plan included, before it is accepted. Shared digits can no longer hide a
  different unit or parcel. ([#43](https://github.com/KyleHaynes/gnafr/issues/43))

## Getting started

- A [quick start script](quick_start.R), linked from the top of the README,
  shows where to download G-NAF and the Queensland PLI, builds a new database,
  geocodes a few addresses and opens the app. ([#45](https://github.com/KyleHaynes/gnafr/issues/45))

## Upgrading

- Run `gnaf_rebuild_street_type_index(con)` once on each database built
  before this version. `gnaf_check_lookups()` now checks for this, and older
  matches in the cache are not reused. ([#43](https://github.com/KyleHaynes/gnafr/issues/43))

# gnafr 2026.12.13

## Geocoder app

- The app has been rebuilt with a cleaner look, a dark mode, and pages for
  Home, Single search, Batch, Database, Settings and Help.
  ([#20](https://github.com/KyleHaynes/gnafr/issues/20))
- Every result explains itself. Hover over a label such as "Review" or
  "Building only" for a short meaning, or click it for the full explanation on
  the new Help page, which covers every label, code and output column.
  ([#20](https://github.com/KyleHaynes/gnafr/issues/20))
- Single search shows how the confidence was worked out point by point, each
  part of your address beside the match, every candidate, and where each
  source puts the address on a map.
  ([#20](https://github.com/KyleHaynes/gnafr/issues/20))
- Batch runs a large file in the background, 100,000 addresses at a time,
  with progress and a cancel button. With a connection you pass in, it
  matches everything in one go, which is faster but keeps the app busy until
  it is done. It gives a summary of what to accept and what to check,
  filters, a map, and a download of only the rows that need a check.
  ([#20](https://github.com/KyleHaynes/gnafr/issues/20))
- You can build the database, add your own addresses, and remove sources from
  the app. Settings has presets and shows the same match as R code.
  ([#20](https://github.com/KyleHaynes/gnafr/issues/20))
- A new R script page writes down everything you do in the app as R code:
  each search, batch, download and database change. Download it and run it to
  repeat the session exactly, with the same settings.
  ([#37](https://github.com/KyleHaynes/gnafr/issues/37))
- A gear in the top bar opens Options, in sections: table spacing and text
  size, which result columns show and in what order, the map background, and
  more. Save your options and match settings as your defaults and they come
  back next time. ([#37](https://github.com/KyleHaynes/gnafr/issues/37))
- Batch results stay quick to page through, even with 100,000 addresses and
  100 rows a page. A row's full details load when you open it.
  ([#38](https://github.com/KyleHaynes/gnafr/issues/38))
- Batch now says why when a CSV has no addresses in it, or when few or none
  match, instead of finishing with no results. A one-column CSV of addresses
  with commas in them is now read correctly; before, each address was split
  in two. ([#40](https://github.com/KyleHaynes/gnafr/issues/40))

## Match interpretation

- `gnaf_match_diagnostics()` explains each match: how complete the address
  was, how many candidates came back, and why a match may need checking. It
  never accepts a match for you.
  ([#27](https://github.com/KyleHaynes/gnafr/issues/27))

## Matching

- Before a match is accepted unseen, gnafr now checks it against what you
  wrote: no number left out, nothing you gave changed, and no real street
  "corrected" into another. An address G-NAF holds twice in different places
  always goes to review. A new `action_reason` column says why a match was
  held back. See [how this keeps wrong matches out](reports/FAST_LOOKUP_SAFETY.md).
  ([#39](https://github.com/KyleHaynes/gnafr/issues/39))
- `gnaf_check_lookups()` checks a database's fast lookups: that they are up
  to date, that each one leads to a single address, and that made-up addresses
  are never accepted. ([#39](https://github.com/KyleHaynes/gnafr/issues/39))
- More wrong matches are held back for a check: a street G-NAF spells two
  ways (AUTON & JOHNSON and AUTON AND JOHNSON), a lot typed as LT 48 that was
  read as house number 48, and a building other than the one you wrote. In a
  100,000-address test, wrong matches accepted unseen fell from 18 to 3, and
  those 3 were typos that spelled another real address. Run
  `gnaf_rebuild_det_keys(con)` once so this check stays fast.
  ([#42](https://github.com/KyleHaynes/gnafr/issues/42))
- Pasted addresses can include semicolons, a country after the postcode, a
  state written as Q.L.D. or QLD4054, or an apartment written as APT3.
  ([#17](https://github.com/KyleHaynes/gnafr/issues/17))
- More forms such as U3 or APT3 can match straight away. If an address appears
  in two states, writing the state can settle the tie. See [how fast lookups
  work and how much space they use](reports/DETERMINISTIC_LOOKUPS.md).
  ([#12](https://github.com/KyleHaynes/gnafr/issues/12))
- **New scoring.** Each match now has a `confidence` from 0 to 100, a
  `match_level` saying how far down the address it matched, a `status`
  (matched, tied or ambiguous) and a suggested `action` (accept, accept with
  changes, or review). In our tests 98.6% of addresses can now be accepted
  without checking, up from 77%, and there are fewer wrong answers.
  ([#13](https://github.com/KyleHaynes/gnafr/issues/13))
- Shortened or reworded street names now match, such as "Gly" for Gully,
  "Saint" for St or "Mount" for Mt.
  ([#13](https://github.com/KyleHaynes/gnafr/issues/13))
- The old scoring is still there for now: use `scoring = "legacy"`.
  ([#13](https://github.com/KyleHaynes/gnafr/issues/13))
- Addresses that are spelt right, or have just one slip (a wrong or missing
  postcode, suburb or street type), are now matched straight away, without
  guesswork. These show `match_basis = "deterministic"`. If an address could
  be more than one place, it still goes through the normal scoring.
  ([#12](https://github.com/KyleHaynes/gnafr/issues/12))
- A result whose candidates all scored too low now says `below_min_score`
  instead of `no_candidate`.
  ([#9](https://github.com/KyleHaynes/gnafr/issues/9))

## Checked against Queensland's own address list

- Matching was checked against Queensland's property index (the PLI), written
  several ways. Near matches that turned out wrong more often than right are now
  offered for a check instead of accepted: a number inside a range (12 for
  10-14), another street type (Road for Street), a lot read as a house number,
  and 12 for 12A. ([#36](https://github.com/KyleHaynes/gnafr/issues/36))
- An address with a lot but no house number ("Lot 3 Ridge Road") is never
  accepted without a check, because the same lot number often appears on more
  than one plan along a road. ([#35](https://github.com/KyleHaynes/gnafr/issues/35))
- A quick match that fixes the suburb or street type is now only taken when
  the address as written is really nearby; otherwise it is scored and offered
  for a check. ([#34](https://github.com/KyleHaynes/gnafr/issues/34))
- `dev/benchmark_pli.R` runs this check on your own copy of the PLI.
  ([#36](https://github.com/KyleHaynes/gnafr/issues/36))
- A self-test hands gnafr 100,000 official Queensland addresses: 99.6% are
  read into the right parts, 99.7% come back as themselves, and none is
  accepted as a different address. Run `dev/selftest_official.R` on your own
  database; see [the results](reports/OFFICIAL_SELF_TEST.md).
  ([#21](https://github.com/KyleHaynes/gnafr/issues/21))

## Addresses with missing parts

- Addresses written without a street type now match far more often, for
  example "52 Home Hill, Ayr" for Home Hill Road, or "8 Park Rise, Bli Bli" for
  Park Rise Lane. ([#17](https://github.com/KyleHaynes/gnafr/issues/17))
- Without a street type or commas, the known suburbs are used to tell where
  the street ends: "122 Mount Cotton Capalaba 4157" and "5 Smith North Lakes"
  now match. ([#17](https://github.com/KyleHaynes/gnafr/issues/17))
- A letter written apart from the house number ("12 A Smith St") is now read
  as 12A when the street confirms it.
  ([#17](https://github.com/KyleHaynes/gnafr/issues/17))
- When the suburb is left out and the same address exists in two suburbs with
  that postcode, the result is marked tied for review instead of picking one.
  ([#17](https://github.com/KyleHaynes/gnafr/issues/17))
- A street direction written before the suburb ("18 Hall St South Mount
  Morgan") is now read as part of the street when no such suburb exists.
  ([#17](https://github.com/KyleHaynes/gnafr/issues/17))
- Initials such as "L.G. Smith" are no longer read as a level, and "XXX"
  placeholders are ignored.
  ([#22](https://github.com/KyleHaynes/gnafr/issues/22))
- A new test, `dev/benchmark_edge_cases.R`, measures how matching copes with
  each of these and other common slips.
  ([#17](https://github.com/KyleHaynes/gnafr/issues/17))

## Address sources

- When G-NAF and the Queensland PLI both have an address, the PLI's point is
  now kept instead of thrown away. Results show how many sources agree
  (`n_sources`) and how far apart their points are (`source_distance_m`).
  ([#16](https://github.com/KyleHaynes/gnafr/issues/16))
- You can add other address lists with `gnaf_add_source()`. Only addresses the
  database doesn't already have are added; the rest are linked.
  ([#16](https://github.com/KyleHaynes/gnafr/issues/16))
- `gnaf_build_db(sources = list(pli = path))` builds G-NAF and adds the PLI in
  one go. `gnaf_remove_source()` takes a source out again.
  ([#16](https://github.com/KyleHaynes/gnafr/issues/16))
- Loading the PLI now recognises more addresses G-NAF already has, even when
  written differently (a unit code or word, Saint or St, Mount or Mt, a guessed
  postcode), so far fewer are added twice. It no longer links a PLI address to
  the wrong G-NAF address, and it reports labels that G-NAF holds twice.
  ([#33](https://github.com/KyleHaynes/gnafr/issues/33))

## Fixes

- Old cached results are no longer reused after the scoring rules changed.
  ([#8](https://github.com/KyleHaynes/gnafr/issues/8))
- Loading a flat G-NAF CSV now marks alias addresses as aliases and writes
  street types in full (STREET, not ST), so exact lookups find them.
  ([#10](https://github.com/KyleHaynes/gnafr/issues/10))
- Our accuracy test now uses fixed test addresses and no longer counts some
  right answers as wrong. ([#7](https://github.com/KyleHaynes/gnafr/issues/7))
- Building a database no longer runs out of memory on a 32 GB computer. gnafr
  now limits its memory use to suit what's free when you connect, and a
  Queensland build needs only about 4 GB.
  ([#30](https://github.com/KyleHaynes/gnafr/issues/30))
- On a newly built database, the quick route for clean addresses never
  worked, so matching was slower than it should be. If your database was
  built before this fix, run `gnaf_rebuild_det_keys(con)` once, or rebuild it.
  ([#31](https://github.com/KyleHaynes/gnafr/issues/31))
- `address_perturb_sample()` no longer puts a typo into the house number, which
  turned a test address into a different real address and made right answers
  look wrong. ([#41](https://github.com/KyleHaynes/gnafr/issues/41))

## Speed

- **This release against 0.0.4**, on the same 100,000 Queensland addresses
  with typos: 52 seconds instead of 271 (5 times faster), and the right
  address for 99.0% instead of 97.5%. See
  [the comparison](reports/RELEASE_BENCHMARK_2026-12-13.md).
  ([#19](https://github.com/KyleHaynes/gnafr/issues/19))
- **Large batches are about twice as fast again.** 100,000 addresses now take
  about 35 seconds on a Queensland database, so 700,000 take 4 to 5 minutes.
  Addresses are now stored in postcode order, so a search reads only the part
  of the database it needs. Rebuild your database to get this; building it is
  also quicker.
  ([#32](https://github.com/KyleHaynes/gnafr/issues/32))
- **Bulk matching is about 2 to 4 times faster.** Streets that can't be a good
  match are ruled out early, before any addresses are compared.
  ([#28](https://github.com/KyleHaynes/gnafr/issues/28))
- Matching reads less from the database, and repeated addresses in a batch are
  only worked out once. ([#28](https://github.com/KyleHaynes/gnafr/issues/28))
- About a third of typical addresses now skip the slow scoring step, so big
  batches run roughly 10% faster again.
  ([#12](https://github.com/KyleHaynes/gnafr/issues/12))
- The new scoring makes big batches about a third slower than the old scoring.
  `scoring = "legacy"` is the quicker option if you don't need it.
  ([#15](https://github.com/KyleHaynes/gnafr/issues/15))

## Releases

- Versions are now dates: this is 2026.12.13. Each version that reaches `main`
  is tagged (`v2026.12.13`) and published on the
  [releases page](https://github.com/KyleHaynes/gnafr/releases) with its notes
  from this file. The README shows how to install a particular release and how
  to check which one you have.
  ([#26](https://github.com/KyleHaynes/gnafr/issues/26))

# gnafr 0.0.6

The first release since 0.0.3, so it also carries the unreleased 0.0.4 and
0.0.5 below. **Upgrading from 0.0.3? Read these four things:**

- **Scores will change.** Matching now puts far more weight on the house number
  and the unit, and much less on the street name (0.0.4). A wrong house number
  used to cost very little; now it costs a lot.
- **The match cache is emptied.** Everything cached by an earlier version is
  discarded, because the addresses and scores it holds are no longer the ones
  gnafr would produce. The first run after upgrading is slower while it refills.
- **`addresses` is now optional** in `gnaf_match()`, so you can look up G-NAF
  PIDs on their own (0.0.5). Calls that pass addresses are unaffected.
- **`library(gnafr)` now masks `View()`**, and prints the usual masking notice.
  Use `utils::View()` for the original.

## Fixes

- **Streets whose type G-NAF leaves blank are findable again.** Some G-NAF
  records keep the type word inside the street name (`THE POINT CIRCUIT`, with
  no street type). Matching compared that against the parsed street name
  (`THE POINT`), which can never be equal, so those streets were invisible to
  both searches that match on street name — including the one that exists for a
  house number G-NAF does not list yet. Such an address came back unmatched, or
  matched to an unrelated street that happened to have that number in the same
  postcode.
- **A custom address is no longer hidden by a G-NAF one.** An input could be
  answered from the address-label index and retired before the custom address
  was looked for, so a custom record competing with a G-NAF address was
  silently ignored — despite `gnaf_add()` promising custom records are included
  in every match. The index is now skipped when the database holds custom
  addresses; pass `include_custom = FALSE` to use it against G-NAF alone.
- **A label that two addresses can claim now names neither.** It used to answer
  with whichever one owned the label outright, which presented a coin flip as a
  certainty. Those inputs now go to the full matcher, which scores and ranks the
  candidates.
- **`gnaf_build_street_aliases(overwrite = TRUE)` can no longer destroy the rows
  it is replacing.** It deleted the street-only rows and rebuilt them without a
  transaction, so an interrupted run left none at all — and nothing reported it,
  while every street-without-a-number input quietly stopped matching. Rebuilding
  the suburb and street-type indexes is now all-or-nothing too, and the
  street-type rebuild works out its replacements before clearing anything.
- **Unit and level words in `address_label` are now spelled out.** G-NAF stores
  codes (`APT`, `SE`, `L`) and labels carried them through, while the rest of
  gnafr works in full words — so a stored `APT 210 ...` and an input of
  `APARTMENT 210 ...` never met, and unit and level addresses missed the fast
  path. New labels read `APARTMENT`, `SUITE`, `LEVEL`, as street types already
  did. Existing databases keep their old labels and still work, because both
  spellings are indexed; reload to get the new labels.
- **`gnaf_init()` now adds the `source` column** to a database made before that
  column existed. `gnaf_load_pli()` tells you to run `gnaf_init()` to add it,
  and it never did, so the advice could not be followed.
- **PLI postcodes are no longer lost** when one Queensland address in G-NAF has
  no suburb recorded. A single such row stopped every alias suburb from
  contributing a postcode, and the affected PLI addresses were dropped as having
  none.
- **A label and the postcode stored beside it can no longer disagree.** An
  unusable postcode in the raw extract left text in the label while the column
  fell back to a different value, which made those rows unreachable by label.
- **The short form of a street type is applied to the street**, not to a
  building name that repeats it (`MAIN STREET CENTRE 5 MAIN STREET`).
- **Viewing a result with no rows** says it is empty instead of failing. The
  check counted columns, so anything with columns and no rows slipped through.
- **A geography can no longer be registered over gnafr's own tables** — the
  reserved list had not kept up with the newer indexes.
- **An absurdly long house number** no longer produces a coercion warning out of
  `address_parse()`.
- Removing custom addresses cleans up in the right order if it fails partway,
  and a custom address with no coordinates no longer sends the wrong column type
  to the database.

## Speed

- **The index of already-clean labels is always consulted.** It was skipped
  unless at least 5% of a batch was already in exact G-NAF form, which turned it
  off for precisely the abbreviated addresses (`12 Smith St`) it exists to
  catch.
- **An address already settled by the exact-component search is no longer
  searched for again** by the street-name fallback.
- **`sample_gnaf()` no longer sorts the entire table** to return ten rows, and
  reports address tables only, not gnafr's internal indexes.
- Fewer round trips rebuilding the street-type overlay, and statistics are now
  collected on the label index so the query planner can see it.

## Also new since 0.0.3

Added during 0.0.4/0.0.5 but not previously written up:

- **`View()` and `View2()`** hand your data to whichever viewer the session
  provides — VS Code, RStudio or the built-in grid — instead of failing when one
  front end has replaced another. `options(suppress = TRUE)` stops them opening
  anything, which helps when re-running a script. `View2()` is the same without
  the `envir` argument.
- **`collapse_same_coordinates = TRUE`** on `gnaf_load()`, `gnaf_load_psv()` and
  `gnaf_build_db()` drops sub-addresses whose parent building has identical
  coordinates, shrinking the table searched. Off by default: it gives up
  unit-level detail and can change match coverage. To keep every record and only
  change the address returned, use `gnaf_match(return_primary = TRUE)` instead.

## Packaging

- `NEWS.md` was committed as `NEWS.MD`, which R does not recognise on Linux or
  macOS, so `news(package = "gnafr")` found nothing.
- `vscode-R` was committed as a submodule reference with no `.gitmodules`, which
  broke a fresh clone on every platform. It is now ignored.
- `stats`, `tools` and `grDevices` are declared, and `R (>= 4.0)` is recorded as
  the minimum (the viewer wrappers need it).
- `read_shapefile()` defaults to the SA2 boundaries shipped with the package
  rather than a `C:/temp` path.
- `?gnafr` renders its function index properly instead of as raw markdown, and
  the index now lists `View()` and `View2()`.


# gnafr 0.0.5

## Matching

- **Look up an address by its G-NAF PID.** `gnaf_match()` takes
  `address_detail_pid` for rows whose PID you already know. Each is fetched
  directly, with every component at full marks and
  `match_basis = "address_detail_pid"` — no parsing, scoring or caching. It runs
  alongside `addresses`, so a mixed vector of known PIDs and free text resolves
  in one call, and `addresses` may be left out entirely. Derived alias PIDs
  resolve too. A PID that is not in the database falls back to the row's address
  text if one was given, and otherwise returns
  `match_status = "pid_not_found"`.

## Speed

- **Matching does fewer passes over the address table.** The number pre-filter
  was split into six separate branches for any batch over 100 inputs, each one
  its own scan of the table. The suburb path now always uses a single pass, and
  the postcode path only splits above 10,000 inputs. Results are identical
  either way — this is purely a question of cost.

  On Queensland (13.9M rows, 16 threads, cache off), 2,000 inputs:
  `gnaf_match()` 35.6s → 24.1s, of which the suburb path 8.7s → 2.1s and the
  postcode path 17.1s → 12.4s. The suburb path gains at every size tested. For
  the postcode path the crossover is somewhere between 8,000 and 15,000 inputs,
  so 10,000 is a mid-range estimate rather than a sharp optimum. Re-measure
  before retuning it: page-cache state moves timings by 10-15%.

## Data loading

- **Queensland's Property Location Index can be added.** `gnaf_load_pli()` adds
  the PLI addresses G-NAF does not already have, as a step after
  `gnaf_build_db()`. They arrive as ordinary addresses with `source = "pli"` and
  PIDs like `PLI12345`, wrangled the way G-NAF is: labels built by the loader's
  own code, lots used only where there is no street number, unit and
  street-number suffixes kept, street directions turned into G-NAF's codes,
  postcodes filled in from G-NAF, and coordinates converted from GDA94 to
  GDA2020 (checked against G-NAF's own points). Two addresses differing only by
  building name, or by `UNIT` against `SHOP`/`SUITE`, count as the same address.
  It reports how many were already present and how many were added. On a
  Queensland database and the 26 September 2026 extract, 95.5% of the PLI was
  already in G-NAF and 124,039 addresses (4.4%) were added. See
  `Adding PLI.md`.


# gnafr 0.0.4

## Matching

- **Number and unit credit now depends on the street agreeing.** A house number
  or unit only locates an address within a street, so it says nothing when the
  street itself differs. Credit for both is scaled by street-name agreement:
  unchanged for the same street or when either street name is missing, near zero
  for an unrelated street. Previously a different street that happened to share
  the number and unit could take the full number and unit weight and outrank the
  right street whose number G-NAF does not list yet.

  On real Queensland addresses retyped with a house number that does not exist
  on their street, the wrong street was returned for 79% of inputs without a
  unit and 48% with one; now 1% and 3%. On the simulated typo benchmark,
  correct-PID moves 78.9% → 78.3% and about 1% of inputs move from matched to
  unmatched, roughly half of them previously wrong. `total_score` is still the
  sum of its component columns, and `gnaf_match_features()` still reports raw
  agreement, unaffected by the scaling, so a fitted model's inputs do not shift
  underneath it.
- **Default weights rebalanced** to postcode 12, suburb 12, street name 16,
  street type 10, number 30, unit 20 (from 20/15/40/10/10/5). The old weights
  let a wrong unit still score 95.
- **Addresses already in G-NAF form are answered without being parsed.** The
  loaders build an index of every address's label and the common ways people
  write it (`UNIT 5` as `U 5` or `5/12`, `STREET` as `ST`, the state left out).
  An input naming exactly one address is returned straight from it at full
  marks, without being parsed, standardised or scored. On 1.4 million labels
  from a Queensland database a call fell from 668s to 54s. Only ordinary
  addresses are indexed, and anything ambiguous goes to the full matcher. Add it
  to an existing database with `gnaf_rebuild_exact_index(con)`; both loaders take
  `exact_index = FALSE` to defer it.
- **An exact label resolves to the address that owns it.** The previous
  exact-label stage could return a street synonym that happens to share a real
  address's label (right PID on 97.7% of a 1.4 million label sample, now 99.9%),
  and reported lot-only labels as `weighted` even at 100 points, which sent
  about 7% of exact labels down the slow path.
- **Results answered from the label index are not written to the match cache**,
  since they never read it. Without this a batch of clean addresses inserted
  every one of its rows.
- **Equal scores break the tie on the nearest house number**, then on PID, so an
  address whose number is missing resolves to the closest real house on the
  street rather than the lowest PID.

## Address parsing

- **Suburbs are no longer split across a street-type word.** `19 EXCALIBUR CT
  PARADISE, POINT QLD 4216` read the street type as `PARADISE` and the suburb as
  `POINT`; it now reads street `EXCALIBUR`, type `COURT`, suburb
  `PARADISE POINT` — the same as if the comma were in the right place. A comma
  landing inside a suburb name is repaired when the word before it is a suburb
  word following a street type.
- **Eighteen words that end suburb names far more often than they are used as
  street types** are now read that way when a street type comes first:
  `PARADISE`, `LOOKOUT`, `DOWNS`, `RANGE`, `BRANCH`, `ESTATE`, `RIDGE`, `COVE`,
  `HARBOUR`, `GAP`, `RESERVE`, `GARDENS`, `POCKET`, `LANDING`, `GRANGE`, `NEST`,
  `FLAT`, `JUNCTION` (Surfers Paradise, Point Lookout, Bracken Ridge, The Gap).

  Chosen by counting every distinct Queensland street and suburb pair: correct
  parses on comma-less inputs rise from 97.1% to 98.5% with none made worse, and
  150 more of the 5,967 Queensland suburbs parse correctly with no regressions.
  `CORNER` was tried and left out, being a real street type (`Blue Hills
  Corner`).

## App

- `gnaf_app()` takes its weights and fallback threshold from the package
  defaults, so it no longer starts on the superseded 20/15/40/10/10/5 weights —
  which, being non-default, also silently bypassed the match cache.
- The threshold filter and the app list results by rank rather than by score.

## Misc

- `library(gnafr)` prints a categorised index of every function. Silence it with
  `options(gnafr.verbose = FALSE)` before loading, or wrap the call in
  `suppressPackageStartupMessages()`. The same index appears on `?gnafr`.


# gnafr 0.0.3

## Address parsing

- Read a descending hyphenated pair after a flat marker as a unit and a street
  number, so `U 6019-6 Parkland Bvd` parses as unit `6019`, number `6` instead
  of a single `6019-6` unit range. Ascending or equal ranges (`Unit 1-19`) are
  still unit ranges, and the pair is left alone when a separate street number
  is also present.
- Recover missing locality boundaries for adjacent-letter swaps such as
  `UBRLEIGH HEADS` and `SUFRERS PARADISE`, using a unique postcode/state
  reference match and preserving the typed spelling for scoring.
- Keep `ST` as the street type after a compass word in the name (e.g.
  `LITTLE WEST ST WINSTON`), while continuing to recognise `ROAD ST LUCIA`.
  Invalidate cached scores from the previous parsing rules.
- Keep `RIVER HEADS` and `LITTLE RIVER` together as localities when an earlier
  street type establishes the boundary, while retaining genuine `RIVER` types.
- With locality fallback enabled, recover a missing locality from a unique
  multi-word tail within one edit of a reference locality in the supplied
  postcode/state. Preserve the input spelling for scoring and reject ambiguous
  recoveries. This fixes `89 THE ESPLANADE S LUCIA QLD 4067` without treating
  `S LUCIA` as an exact match to `ST LUCIA`. Older match-cache entries are ignored.
- Recognise a state/territory written as its full name (`QUEENSLAND`) or, next
  to a postcode, a bare initial (`Q`), instead of absorbing it into the
  locality. `NSW`/`NT` share the initial `N`, so neither gets a bare-letter form.
- Fix an inconsistency where a typo inside a flat/unit/building prefix (e.g.
  `"UNIT 3 221 The Avene"`) could split a whole-name street like "The Avenue"
  into a fake name + type, something the correctly-spelled address never did.
  Fix a related bug where the same kind of prefix, without a comma, could
  make the parser read the house number itself as the street name (e.g.
  `"UNIT 5 10 Esplanade"`).

## Matching and scoring

- Rank candidate addresses by exact component matching: fully exact matches first,
  then unique otherwise-exact matches with a different postcode, then remaining
  candidates by weighted score. Require matching state and street type when supplied,
  and exact street number, street name, and locality for special preference. Add
  `match_basis` field to indicate ranking category (`exact_components`, 
  `postcode_only`, `weighted`, or `NA`). With locality fallback enabled, run a
  targeted exact-locality search across postcodes for sufficiently specified
  inputs, independent of weighted scores. Bumps the match-cache algorithm version,
  so old cached entries are no longer served.
- Some real GNAF records have a blank street type, with any type word baked
  into the street name instead (e.g. `street_name = "THE POINT CIRCUIT"`,
  `street_type = NULL`) - about 0.9% of rows in a full GNAF load. Scoring now
  compares these against a backfilled name/type split (new
  `gnaf_street_type_index`, built by `gnaf_load`/`gnaf_load_psv`/`gnaf_add`
  and rebuildable via `gnaf_rebuild_street_type_index()`) instead of the raw,
  type-inclusive street name, fixing an otherwise-correct match scoring well
  below its true quality. Bumps the match-cache algorithm version, so old
  cached scores for these rows are no longer served. **Existing databases
  need one explicit `gnaf_init(con)` call after upgrading** to create and
  backfill the new index - `gnaf_match()` does not call it automatically.
 - Add a compact `gnaf_street_type_index` and an accompanying
   `gnaf_rebuild_street_type_index()` convenience function to derive a
   best-effort `(effective_name, effective_type)` split for `street_name`
   values whose `street_type` is missing. Both the SQL bulk path and the R
   scoring code overlay this backfilled split so blank-type rows compare
   like-for-like with parsed input. The index is created and backfilled by
   `gnaf_init()` when needed; `gnaf_add()` updates the index for new custom
   rows and `gnaf_remove_custom()` triggers a rebuild when rows are removed.
 - Bump the match-cache algorithm (now v16) to reflect the street-type and
   locality-recovery changes; previously cached matches for affected rows are
   invalidated.
- Prefer explicit street numbers over lots in retrieval and scoring, and prevent
  lot-only labels from supplying a fallback house number. Ignore older cache entries.
- Add `gnaf_match_features()` for separate identifier conflicts, missing evidence,
  unweighted component agreement, both text comparisons and returned-candidate ties.
- Allow `gnaf_text_scores(input = "standardised")`; the default remains normalised
  raw input. Neither text comparison participates in the current ranking.
- Add a development workflow for logistic calibration against verified labels,
  with separate validation and test groups. No learned model is enabled by default.
- Short-circuit the common DuckDB scoring cases so unchanged values skip
  expensive work: already-canonical street types use a constant `IN` set instead
  of walking every abbreviation CASE arm, digitless street-only alias labels skip
  the street-specific number-token regex, suffixes are only extracted when a
  digit-letter sequence is present, and zero-padding stripping only runs its
  regex on values starting with `0`. Returned candidates and scores are unchanged.

## Documentation and validation

- Add `dev/benchmark_match_speed.R` and `simple_benchmark.R` to reproduce
  end-to-end `gnaf_match()` timings, including optional DuckDB SQL profiles and
  baseline comparison for the scoring speed-ups above.

# gnafr 0.0.2

## Address parsing

- Recognise the bare `U` unit marker, including addresses such as `U 20, 25 Smith St`.
- Preserve unit ranges such as `Unit 1-19`, including spaced hyphens, attached
  markers (`U1-19`), slash notation, and building-name prefixes.
- Parse `40/B` as street number `40` with suffix `B`, including combinations
  such as `Unit 3 40/B` and `3/40/B`, without losing the unit.
- Improve street/locality boundaries for multi-word and hyphenated suburbs,
  including `Flinders View`, `Eight Mile Plains`, `Kippa-Ring`, and `West End`.
  Keep `Rocky View` intact as a locality for subsequent reference matching.
- Preserve directional suburbs such as `North Lakes` and genuine street types
  in addresses such as `10 High St` and `10 Mount View St`.
- Support leading postcode/state pairs such as `4012 QLD Nundah`, including
  locality sections after a street comma and extra commas around geographic fields.
- Preserve multi-word building names ending in plural dwelling words, such as
  `Park View Apartments`, while retaining contextual dwelling-marker typo repair.
- Normalise pasted whitespace, HTML space entities, Unicode hyphens, and spacing
  around ranges and slash numbers. Repair malformed encoding before parsing and
  matching while preserving the original `input_raw` value.

## Matching and scoring

- Blend reshaped Jaro-Winkler similarity with squared normalised
  Damerau-Levenshtein similarity for street and suburb names. Reserve full credit
  for equal normalised names and halve fuzzy name credit for opposing directions.
- Award limited postcode credit for a single adjacent-digit transposition when
  the leading digit is unchanged, alongside the existing numeric proximity tiers.
- Treat equivalent street-type abbreviations consistently and ignore leading
  zero padding on numeric lot, unit, and level identifiers while preserving suffixes.
- Keep R and DuckDB scoring consistent, including fractional weights and UTF-8
  comparisons. Update candidate pruning to use the revised scoring rules and
  recognise equivalent zero-padded lot numbers.
- Invalidate matches cached under earlier scoring or parsing rules, including
  cases where repaired components leave the standardised address text unchanged.

## Documentation and validation

- Document the scoring formulas and parser normalisation behaviour. Matching
  scores measure component agreement and are not calibrated probabilities.
- Add regression coverage for parser edge cases, malformed encoding, cache
  invalidation, scoring consistency, and candidate pruning, plus a scoring benchmark.
