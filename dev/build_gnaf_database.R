# =============================================================================
# build_gnaf_database.R
#
# How to build a good gnafr database, end to end.
#
# This reference script builds a Queensland lookup from G-NAF Standard.
# Set the DuckDB path and Standard directory to suit your download.
# For the same build in one call, use gnaf_build_db(con, standard_dir).
# =============================================================================

library(gnafr)

con <- gnaf_connect("C:/temp/gnaf.duckdb")
standard_dir <- "C:/temp/gnaf/G-NAF/G-NAF MAY 2026/Standard"

# On machines where the load has crashed the R session (DuckDB out-of-memory
# aborts kill R outright — common on locked-down work PCs where endpoint
# software eats into DuckDB's default 80%-of-RAM budget, and many-core CPUs
# raise the peak footprint further), connect with explicit caps instead:
#
#   con <- gnaf_connect("C:/temp/gnaf.duckdb",
#                       memory_limit   = "4GB",   # well under *free* RAM
#                       threads        = 4,
#                       temp_directory = "C:/temp/duckdb_spill")
#
# See "If loading G-NAF crashes the R session" in README.md.

# -----------------------------------------------------------------------------
# Step 0: Schema
#
# gnaf_init() creates the address tables, locality index and match cache.
# It's safe to call on an existing database: every
# CREATE is IF NOT EXISTS, and any columns added to the schema since the
# database was first built are migrated in via ALTER TABLE ADD COLUMN IF NOT
# EXISTS. Always call it first, including on databases you've built before —
# it's how older databases pick up schema changes.
# -----------------------------------------------------------------------------
gnaf_init(con)

# -----------------------------------------------------------------------------
# Step 1: Load G-NAF Standard
#
# DuckDB joins the PSV tables directly, including official address, locality
# and street aliases and links between primary and secondary dwellings.
# -----------------------------------------------------------------------------
gnaf_load_psv(con, standard_dir, state = "QLD")

# -----------------------------------------------------------------------------
# Step 2: Canonicalise street types  (usually a no-op — see why below)
#
# Free-text addresses mix abbreviated and full street types ("RD" vs "ROAD",
# "AV" vs "AVENUE"), and gnaf_match()'s street_type score expects both sides
# of a comparison to use the same convention to award full credit. gnaf_load_psv()
# already canonicalises STREET_TYPE inline at insert time, so immediately
# after Step 1 this is a no-op.
#
# It earns its place in this script for one reason: it's the fix for any
# database that was built *before* that inline canonicalisation existed.
# Running it here makes the script idempotent regardless of how old the
# database underneath it is, instead of silently leaving stale, un-normalised
# street types behind on an upgrade.
# -----------------------------------------------------------------------------
gnaf_canonicalize_street_types(con)

# -----------------------------------------------------------------------------
# Step 3: Build street-only aliases
#
# This is the alias derivation: gnaf_build_street_aliases() doesn't read any
# new file — it derives new rows *from gnaf_addresses itself*, one per unique
# (street_name, street_type, street_suffix, locality, state, postcode)
# combination already loaded, with a synthetic, number-free address_label and
# alias_type = "street_only".
#
# Why: gnaf_match()'s number pre-filter requires an input with a parsed house
# number to match a candidate row whose number is NULL or in range — a
# numbered input can never accidentally match a number-free row. That means
# street-only rows are inert for normal matching and only ever get used by
# the street-only *fallback* path (street_only_fallback = TRUE in
# gnaf_match()), which exists for inputs that survive every other path
# unmatched — typically because the specific house number is missing from
# GNAF (new subdivision, GNAF hasn't caught up yet) or the input genuinely
# has no number. Without these rows, those inputs have nothing to fall back
# to and stay unmatched even though the street unambiguously exists.
#
# It's idempotent: derived PIDs are an MD5 of the key fields, so re-running
# without overwrite = TRUE silently skips aliases that already exist.
# -----------------------------------------------------------------------------
gnaf_build_street_aliases(con)

# -----------------------------------------------------------------------------
# Step 4: Rebuild the locality search index  (usually automatic)
#
# gnaf_load_psv() and gnaf_add() rebuild gnaf_locality_index
# for you after they finish, so this is normally nothing to think about. It
# exists as a callable step because gnaf_match()'s locality-fallback path
# (mistyped or wrong postcode, but a recognisable suburb name) runs a
# Jaro-Winkler scan over this ~3k-row index rather than the full multi-million
# row address table — that's the whole reason it's fast. The only time you
# need to call it yourself is after bulk deletes/updates run outside of
# gnafr's own load functions (e.g. raw DBI::dbExecute DELETEs), which is rare
# enough that it's worth calling explicitly here as cheap insurance.
# -----------------------------------------------------------------------------
gnaf_rebuild_locality_index(con)

# -----------------------------------------------------------------------------
# Step 5 (optional): Custom addresses
#
# Anything that isn't in GNAF — a brand-new subdivision GNAF hasn't published
# yet, a PO box, an internal site code — can be added to a separate
# custom_addresses table via gnaf_add(). It's unioned into gnaf_match()
# transparently (include_custom = TRUE, the default), scored with the exact
# same logic as GNAF rows, and kept in its own table specifically so it's
# never confused with or overwritten by a future gnaf_load_psv(overwrite = TRUE).
#
# Left commented out here since it's data-specific, not a universal build
# step — uncomment and adapt when you actually have custom records to add.
# -----------------------------------------------------------------------------
# gnaf_add(con, data.table::data.table(
#   number_first  = 1,
#   street_name   = "EXAMPLE",
#   street_type   = "STREET",
#   locality_name = "SAMPLETON",
#   state         = "QLD",
#   postcode      = 4999
# ))

# -----------------------------------------------------------------------------
# Step 6: Verify
#
# gnaf_status() confirms both tables exist and reports row counts at a glance
# — the cheapest possible sanity check that Step 1 actually loaded what you
# expected. sample_gnaf() pulls a few random rows so you can eyeball that
# columns landed in the right place (street types canonicalised, the new
# PRIMARY_SECONDARY/PRINCIPAL_PID columns populated, etc.) before trusting the
# database with real matching.
# -----------------------------------------------------------------------------
gnaf_status(con)
sample_gnaf(con, n = 5)

gnaf_disconnect(con)
