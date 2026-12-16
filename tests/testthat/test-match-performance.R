test_that("number token extraction preserves prefixes, boundaries and unusual streets", {
  pairs <- data.table::data.table(
    address_label = c(
      "10 MAIN ROAD", "UNIT 2/10A MAIN ROAD", "LEVEL 3 UNIT 2 10A-12B MAIN ROAD",
      "10   MAIN ROAD", "THE MAIN BUILDING 12B MAIN ROAD",
      "10 MAINLY HOUSE 12 MAIN ROAD", "10 MAIN ANNEX 12 MAIN ROAD",
      "10 A+B ROAD", "10 (OLD) MAIN ROAD", "3 3RD AVENUE",
      "10 MAIN, BRISBANE", "10 MAIN", "10 MAIN\tROAD", "10\tMAIN ROAD",
      "10 MAIN ROAD", NA, "NO NUMBER MAIN ROAD", "10  ", "10 MAIN ROAD",
      "10 MAIN ROAD\n", "10A-12B MAIN ROAD", "unit 2 10a main road"
    ),
    street_name = c(
      rep("MAIN", 7L), "A+B", "(OLD) MAIN", "3RD", rep("MAIN", 7L),
      "", NA, "MAIN", "MAIN", " main "
    ),
    # A stored number skips extraction unless the label has a suffix letter.
    number_first = NA_integer_
  )
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  duckdb::duckdb_register(con, "number_tokens", pairs)
  # Keep the original expression as an oracle, including its NULL and empty
  # street behaviour. An early occurrence of a street in a building name can
  # require searching later in the label.
  original <- paste0(
    "REGEXP_EXTRACT(UPPER(g.address_label), ",
    "'(^|[ /])([0-9]+[A-Z]?(-[0-9]+[A-Z]?)?) +' || ",
    "REGEXP_ESCAPE(UPPER(TRIM(g.street_name))) || '( |,|$)', 2)"
  )
  out <- DBI::dbGetQuery(con, sprintf(
    "SELECT %s AS actual, %s AS expected FROM number_tokens g",
    .candidate_number_token_sql(), original
  ))
  expect_identical(out$actual, out$expected)
  expect_identical(out$actual[1:12],
    c("10", "10A", "10A-12B", "10", "12B", "12", "10", "10", "10", "3", "10", "10"))
})

test_that("split number joins retain the same candidates and component scores", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  rows <- data.table::data.table(
    address_detail_pid = sprintf("P%02d", 1:12),
    address_label = c(
      "10 MAIN ROAD", "10-20 MAIN ROAD", "12 MAIN ROAD", "18-25 MAIN ROAD",
      "30 MAIN ROAD", "UNIT 2 10A MAIN ROAD", "LOT 7 MAIN ROAD", "MAIN ROAD",
      "20-10 MAIN ROAD", "10-10 MAIN ROAD", "0 MAIN ROAD", "10 OTHER ROAD"
    ),
    number_first = c(10L, 10L, 12L, 18L, 30L, NA, NA, NA, 20L, 10L, 0L, 10L),
    number_last = c(NA, 20L, NA, 25L, NA, NA, NA, NA, 10L, 10L, NA, NA),
    lot_number = c(rep(NA_character_, 6L), "7", rep(NA_character_, 5L)),
    street_name = c(rep("MAIN", 11L), "OTHER"), street_type = "ROAD",
    locality_name = "BRISBANE", state = "QLD", postcode = 4000L,
    alias_type = c(rep(NA_character_, 10L), "STREET:SYN", "LOCALITY:SYN")
  )
  suppressMessages(gnaf_add(con, rows))
  inputs <- address_parse(c(
    "10 Main Road, Brisbane QLD 4000", "10-20 Main Road, Brisbane QLD 4000",
    "15 Main Road, Brisbane QLD 4000", "20-10 Main Road, Brisbane QLD 4000",
    "10-10 Main Road, Brisbane QLD 4000", "10A Main Road, Brisbane QLD 4000",
    "Lot 7 Main Road, Brisbane QLD 4000", "Main Road, Brisbane QLD 4000",
    "0 Main Road, Brisbane QLD 4000", "10 Main Road, Brisbane QLD",
    "Lot 7 12 Main Road, Brisbane QLD 4000",
    "Lot 7 10-20 Main Road, Brisbane QLD 4000",
    "Lot 7 10A Main Road, Brisbane QLD 4000"
  ))
  duckdb::duckdb_register(con, "branch_inputs", inputs)
  for (join in c("g.postcode = i.in_postcode", "g.state = i.in_state")) {
    for (alias_types in list(NULL, NA_character_, "STREET:SYN")) {
      alias_sql <- .alias_type_sql(alias_types)
      filter <- if (is.null(alias_sql)) "TRUE" else alias_sql
      for (weights in list(.default_match_weights(),
        list(postcode = 20.5, suburb = 15, street_name = 0,
             street_type = 10, number = 49.5, flat = 5))) {
        expected <- .run_duckdb_score_query(
          con, "branch_inputs", "custom_addresses", join,
          paste(filter, "AND", .number_prefilter_sql()), weights, 20L, 0L
        )
        actual <- .run_duckdb_score_query(
          con, "branch_inputs", "custom_addresses", join, filter,
          weights, 20L, 0L, split_number = TRUE
        )
        for (part in c("matches", "diagnostics")) {
          if (!is.null(actual[[part]])) data.table::setorderv(actual[[part]], names(actual[[part]]))
          if (!is.null(expected[[part]])) data.table::setorderv(expected[[part]], names(expected[[part]]))
          expect_equal(actual[[part]], expected[[part]])
        }
      }
    }
  }
})

test_that("bulk locality fallback preserves numbered, range, lot and suffix matches", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  rows <- data.table::data.table(
    address_detail_pid = c("NUMBER", "RANGE", "LOT", "SUFFIX"),
    address_label = c("10 MAIN ROAD", "10-20 RANGE ROAD", "LOT 7 LOT ROAD", "10A SUFFIX ROAD"),
    number_first = c(10L, 10L, NA, NA), number_last = c(NA, 20L, NA, NA),
    lot_number = c(NA, NA, "7", NA),
    street_name = c("MAIN", "RANGE", "LOT", "SUFFIX"), street_type = "ROAD",
    locality_name = "BRISBANE", state = "QLD", postcode = 4000L
  )
  suppressMessages(gnaf_add(con, rows))
  inputs <- address_parse(rep(c(
    "10 Main Road, Brisbane QLD 4001", "15 Range Road, Brisbane QLD 4001",
    "Lot 7 Lot Road, Brisbane QLD 4001", "10A Suffix Road, Brisbane QLD 4001"
  ), 26L))
  before <- data.table::copy(inputs)
  out <- .match_locality_duckdb(con, inputs, 1L, 80L,
                              .default_match_weights(), TRUE)$matches
  data.table::setorder(out, input_id)
  expect_identical(out$address_detail_pid, rep(rows$address_detail_pid, 26L))
  expect_identical(out$score_number,
                   rep(as.integer(round(.default_match_weights()$number * c(1, 0.7, 1, 1))), 26L))
  expect_identical(inputs, before)
  expect_false(any(grepl("^__gnafr_", DBI::dbListTables(con))))
})

test_that("shared fuzzy localities expand to every input without mixing states", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  suppressMessages(gnaf_add(con, data.table::data.table(
    address_detail_pid = c("A_QLD", "B_NSW"), address_label = "10 MAIN ROAD",
    number_first = 10L, street_name = "MAIN", street_type = "ROAD",
    locality_name = "BRISBANE", state = c("QLD", "NSW"), postcode = c(4000L, 2000L)
  )))
  inputs <- address_parse(rep("10 Main Road, Brisbanx QLD 4999", 6L))
  inputs[, in_state := rep(c("QLD", "NSW", NA_character_), 2L)]
  before <- data.table::copy(inputs)
  out <- .match_locality_duckdb(con, inputs, 2L, 60L,
                              .default_match_weights(), TRUE)$matches
  data.table::setorder(out, input_id, address_detail_pid)
  expect_identical(out$input_id, c(1L, 2L, 3L, 3L, 4L, 5L, 6L, 6L))
  expect_identical(out$address_detail_pid,
                   rep(c("A_QLD", "B_NSW", "A_QLD", "B_NSW"), 2L))
  expect_identical(inputs, before)
})

test_that("postcode score pruning retains every candidate reaching the threshold", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  rows <- data.table::CJ(postcode = c(4000L, 4001L, 4002L, 4003L, 4076L, 4999L),
                          street_name = c("MAIN", "MAINE", "OTHER", "WILLIAM",
                            "MOUNT GRAVATT EAST", "MOUNT GRAVATT WEST"))
  rows[, `:=`(address_detail_pid = paste0("P", .I),
               address_label = paste("10", street_name, "ROAD"),
               number_first = 10L, street_type = "ROAD", locality_name = "BRISBANE", state = "QLD")]
  suppressMessages(gnaf_add(con, rows))
  inputs <- address_parse(c("10 Main Road, Brisbane QLD 4000", "10 Main Road, Brisbane QLD",
    "10 Xilliam Road, Brisbane QLD 4000", "10 Mount Gravatt East Road, Brisbane QLD 4067",
    "10 Main Road, Brisbnae QLD 4000"))
  duckdb::duckdb_register(con, "bound_inputs", inputs)
  for (weights in list(.default_match_weights(),
    list(postcode = 20.5, suburb = 15.5, street_name = 39.5, street_type = 9.5, number = 10, flat = 5),
    list(postcode = 50, suburb = 20, street_name = 0, street_type = 10, number = 15, flat = 5))) {
    all <- .run_duckdb_score_query(con, "bound_inputs", "custom_addresses",
      "g.state = i.in_state", .number_prefilter_sql(), weights, 100L, 0L)$matches
    rescored <- .score_pairs(data.table::data.table(
      in_locality = inputs$in_locality[match(all$input_id, inputs$input_id)],
      locality_name = all$locality_name), weights)
    expect_identical(all$score_suburb, rescored$score_suburb)
    for (threshold in c(60L, 80L, 86L, 95L)) {
      actual <- .run_duckdb_score_query(con, "bound_inputs", "custom_addresses",
        "g.state = i.in_state", .number_prefilter_sql(), weights, 100L, threshold)$matches
      expected <- all[total_score >= threshold]
      data.table::setorder(expected, input_id, match_rank)
      if (nrow(expected) == 0L) {
        expect_null(actual)
      } else {
        data.table::setorder(actual, input_id, match_rank)
        expect_equal(actual, expected)
      }
    }
  }
})

test_that("bulk ranking uses edit evidence and retains zero-padded lot candidates", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  rows <- data.table::data.table(
    address_detail_pid = c("Z_CORRECT", "A_PREFIX", "LOT"),
    address_label = c("10 WILLIAM ROAD", "10 XILLIAMSON ROAD", "LOT 7 MAIN ROAD"),
    number_first = c(10L, 10L, NA_integer_),
    lot_number = c(NA_character_, NA_character_, "7"),
    street_name = c("WILLIAM", "XILLIAMSON", "MAIN"), street_type = "ROAD",
    locality_name = "BRISBANE", state = "QLD", postcode = 4000L)
  suppressMessages(gnaf_add(con, rows))
  parsed <- address_parse(c("10 Xilliam Road, Brisbane QLD 4000",
                             "Lot 007 Main Road, Brisbane QLD 4000"))
  duckdb::duckdb_register(con, "metric_inputs", parsed)
  weights <- .default_match_weights()
  for (split in c(FALSE, TRUE)) {
    score <- function(min_score) {
      out <- .run_duckdb_score_query(con, "metric_inputs", "custom_addresses",
        "g.postcode = i.in_postcode",
        if (split) "TRUE" else .number_prefilter_sql(),
        weights, 1L, min_score, split_number = split)$matches
      data.table::setorder(out, input_id)
      out
    }
    out <- score(0L)
    expect_identical(out$address_detail_pid, c("Z_CORRECT", "LOT"))
    # "Xilliam" is one edit from WILLIAM, so its matching number is credited but
    # scaled by the street similarity; the lot input names its street exactly.
    expect_gt(out$score_number[1L], 0L)
    expect_lt(out$score_number[1L], weights$number)
    expect_identical(out$score_number[2L], as.integer(round(weights$number)))
    # Pruning at exactly the weakest winner's score must keep every winner: the
    # bound on the street-gated number and flat credit may not discard it.
    pruned <- score(min(out$total_score))
    expect_identical(pruned$address_detail_pid, c("Z_CORRECT", "LOT"))
    expect_identical(pruned$total_score, out$total_score)
  }
})

test_that("street-level pruning returns exactly what the row-level bound returns", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  streets <- c("MAIN", "MAINE", "MAIN NORTH", "MAIN SOUTH", "WILLIAM", "OTHER",
               "THE POINT CIRCUIT", "  main  ", NA)
  rows <- data.table::CJ(postcode = c(4000L, 4001L, 4999L, NA),
                         state = c("QLD", "NSW"), street_name = streets,
                         number_first = c(10L, 12L, NA), sorted = FALSE)
  rows[, street_type := "ROAD"]
  rows[street_name == "THE POINT CIRCUIT", street_type := NA_character_]
  # The same spelling with a stored type must not borrow the backfilled split.
  rows <- data.table::rbindlist(list(rows,
    rows[street_name == "THE POINT CIRCUIT"][, street_type := "ROAD"]))
  rows[, `:=`(address_detail_pid = sprintf("P%04d", .I),
              address_label = paste(number_first, street_name, street_type),
              locality_name = "BRISBANE")]
  suppressMessages(gnaf_add(con, rows))
  gnaf_rebuild_street_type_index(con)
  inputs <- address_parse(c(
    "10 Main Road, Brisbane QLD 4000", "12 Main North Road, Brisbane QLD 4001",
    "10 Xilliam Road, Brisbane QLD 4000", "10 The Point Circuit, Brisbane QLD 4000",
    "Main Road, Brisbane QLD 4000", "10 Brisbane QLD 4000",
    "10 Main Road, Brisbane NSW 4999", "10 Zzz Road, Brisbane QLD 4000"))
  inputs[, alt_postcode := rep(c(4001L, 4000L), 4L)]
  duckdb::duckdb_register(con, "street_prune_inputs", inputs)
  blocks <- list(
    list(join = "g.postcode = i.in_postcode", block = c(postcode = "in_postcode")),
    list(join = "g.postcode = i.alt_postcode", block = c(postcode = "alt_postcode")),
    list(join = "g.state = i.in_state", block = c(state = "in_state")))
  weight_sets <- list(.default_match_weights(),
    list(postcode = 20.5, suburb = 15.5, street_name = 39.5, street_type = 9.5, number = 10, flat = 5),
    list(postcode = 50, suburb = 20, street_name = 0, street_type = 10, number = 15, flat = 5))
  compared <- 0L
  for (case in blocks) for (weights in weight_sets) for (threshold in c(1L, 60L, 86L, 95L)) {
    run <- function(street_block) {
      out <- .run_duckdb_score_query(con, "street_prune_inputs", "custom_addresses",
        case$join, .number_prefilter_sql(), weights, 500L, threshold,
        street_block = street_block)$matches
      if (!is.null(out)) data.table::setorder(out, input_id, match_rank)
      out
    }
    expected <- run(NULL)
    expect_identical(run(case$block), expected)
    compared <- compared + NROW(expected)
  }
  expect_gt(compared, 0L)
  expect_false(any(grepl("^__gnafr_", DBI::dbListTables(con))))
})

test_that("state fallback answers inputs with and without a street name", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  suppressMessages(gnaf_add(con, data.table::data.table(
    address_detail_pid = c("NAMED", "LOT"),
    address_label = c("10 MAIN ROAD", "LOT 7 OTHER ROAD"),
    number_first = c(10L, NA), lot_number = c(NA, "7"),
    street_name = c("MAIN", "OTHER"), street_type = "ROAD",
    locality_name = "BRISBANE", state = "QLD", postcode = 4000L)))
  inputs <- address_parse(c("10 Main Road, Brisbane QLD", "Lot 7 Other Road, Brisbane QLD"))
  inputs[2L, `:=`(in_street_name = NA_character_, in_street_type = NA_character_)]
  for (rows in list(1:2, 1L, 2L)) {
    out <- .match_state_duckdb(con, inputs[rows], 1L, 30L,
                              .default_match_weights(), TRUE)
    data.table::setorder(out$matches, input_id)
    expect_identical(out$matches$address_detail_pid, c("NAMED", "LOT")[rows])
    expect_equal(out$matches$match_rank, rep(1, length(rows)))
    expect_identical(sort(out$diagnostics$input_id), inputs$input_id[rows])
  }
})

test_that("comparing each street name once gives the same answers without postcodes", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  # The same names recur across postcodes, states, spellings and blank types.
  rows <- data.table::CJ(postcode = c(4000L, 4001L, 4999L, NA), state = c("QLD", "NSW"),
                         street_name = c("MAIN", "MAINE", "MAIN NORTH", "WILLIAM", "THE POINT CIRCUIT",
                                         "  main  ", "CAFÉ", NA),
                         number_first = c(10L, 12L, NA), sorted = FALSE)
  rows[, street_type := "ROAD"]
  rows[street_name == "THE POINT CIRCUIT", street_type := NA_character_]
  rows[, `:=`(address_detail_pid = sprintf("P%04d", .I),
              address_label = paste(number_first, street_name, street_type),
              locality_name = rep_len(c("BRISBANE", "MILTON"), .N))]
  suppressMessages(gnaf_add(con, rows))
  gnaf_rebuild_street_type_index(con)
  inputs <- address_parse(c(
    "10 Main Road, Brisbane QLD", "10 Main Road, Brisbane QLD", "12 Main North Road, Milton QLD",
    "10 Xilliam Road, Brisbane QLD", "10 The Point Circuit, Brisbane QLD",
    "10 Cafe Road, Brisbane QLD", "Main Road, Brisbane QLD", "10 Main Road, Brisbane NSW",
    "10 Zzz Road, Brisbane QLD"))
  inputs[6L, in_street_name := "CAFÈ"]
  expect_true(all(is.na(inputs$in_postcode)))
  duckdb::duckdb_register(con, "no_postcode_inputs", inputs)
  compared <- 0L
  for (weights in list(.default_match_weights(),
                       list(postcode = 5, suburb = 25, street_name = 30, street_type = 10, number = 20, flat = 10)))
    for (threshold in c(1L, 40L, 60L, 86L)) {
      run <- function(...) {
        out <- .run_duckdb_score_query(con, "no_postcode_inputs", "custom_addresses",
          "g.state = i.in_state", .number_prefilter_sql(), weights, 500L, threshold, ...)
        if (!is.null(out$matches)) data.table::setorder(out$matches, input_id, match_rank)
        if (!is.null(out$diagnostics)) data.table::setorder(out$diagnostics, input_id)
        out
      }
      expected <- run()
      expect_identical(run(street_block = c(state = "in_state")), expected)
      expect_identical(run(street_block = c(state = "in_state"), no_postcode = TRUE), expected)
      compared <- compared + NROW(expected$matches)
    }
  expect_gt(compared, 0L)
})

test_that("counting letters never discards a street name that qualifies", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  names <- c("", "A", "AB", "MAIN", "MIAN", "MAINE", "NORTH MAIN", "SOUTH MAIN", "ESPLANADE", "ESPLANDE",
             "ESPLNDE", "O'BRIEN", "OBRIEN", "CAF\u00c9", "CAFE", "\u00c9COLE", "ECOLE", "1ST", "FIRST",
             "WILLIAM", "GILLIAM", "WILLIAMSON", strrep("LONG NAME ", 8))
  pairs <- data.table::CJ(i_name = names, k_name = names)
  duckdb::duckdb_register(con, "name_pairs_test", pairs)
  axes <- names(.NAME_AXES)
  directions <- function(x, p) paste(sprintf("%s AS %s_%s",
    vapply(.NAME_AXES, function(axis) .name_direction_sql(x, axis), ""), p, axes), collapse = ", ")
  expect_null(.name_letter_limits(0.5))
  for (similarity in c(0.51, 0.54, 0.7, 0.9, 1)) {
    out <- DBI::dbGetQuery(con, sprintf(
      "SELECT i_name, k_name, %s AS similarity, BIT_COUNT(XOR(%s, %s)) <= %s AS kept
       FROM (SELECT *, %s, %s FROM name_pairs_test) c",
      .name_similarity_core_sql("c.i_name", "c.k_name", paste0("c.i_", axes), paste0("c.k_", axes)),
      .name_letter_mask_sql("i_name"), .name_letter_mask_sql("k_name"),
      .name_letter_limit_sql("i_name", .name_letter_limits(similarity)),
      directions("i_name", "i"), directions("k_name", "k")))
    # Blank and non-ASCII street names are always kept by the search itself.
    out <- out[nzchar(out$k_name) & stringi::stri_enc_isascii(out$k_name), ]
    expect_true(all(out$kept[out$similarity >= similarity]))
    expect_true(any(!out$kept))
  }
})

test_that("without a postcode, the other-number search skips only rows that cannot pass", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  suppressMessages(gnaf_add(con, data.table::data.table(
    address_detail_pid = c("SAME", "LABEL", "RANGE", "OTHER", "FAR", "LOT", "LOT8"),
    address_label = c("10 MAIN ROAD, MILTON QLD 4064", "10 MAIN ROAD, AUCHENFLOWER QLD 4066",
                      "8-12 MAIN ROAD, TOOWONG QLD 4066", "99 MAIN ROAD, MILTON QLD 4064",
                      "99 MAIN ROAD, CAIRNS QLD 4870", "LOT 7 MAIN ROAD, MILTON QLD 4064",
                      "LOT 8 MAIN ROAD, MILTON QLD 4064"),
    number_first = c(10L, NA, 8L, 99L, 99L, NA, NA), number_last = c(NA, NA, 12L, NA, NA, NA, NA),
    lot_number = c(rep(NA, 5L), "7", "8"), street_name = "MAIN", street_type = "ROAD",
    locality_name = c("MILTON", "AUCHENFLOWER", "TOOWONG", "MILTON", "CAIRNS", "MILTON", "MILTON"),
    state = "QLD", postcode = c(4064L, 4066L, 4066L, 4064L, 4870L, 4064L, 4064L))))
  inputs <- address_parse(c("10 Main Road, Milton QLD", "8-10 Main Road, Toowong QLD",
                            "Lot 7 Main Road, Milton QLD", "55 Main Road, Milton QLD",
                            "Main Road, Milton QLD", "7 Main Road, Milton QLD", "10 Elm Road, Milton QLD"))
  duckdb::duckdb_register(con, "relaxed_inputs", inputs)
  w <- .default_match_weights()
  for (threshold in c(40L, 60L)) {
    all_rows <- .run_duckdb_score_query(con, "relaxed_inputs", "custom_addresses",
      "g.state = i.in_state AND {eff_street_name} = i.in_street_name", "TRUE", w, 20L, threshold)
    out <- .run_duckdb_score_query(con, "relaxed_inputs", "custom_addresses",
      "g.state = i.in_state AND {eff_street_name} = i.in_street_name",
      if (threshold == 60L) .number_credit_sql() else "TRUE", w, 20L, threshold)
    for (d in list(all_rows$matches, out$matches)) data.table::setorder(d, input_id, match_rank)
    expect_identical(out$matches, all_rows$matches)
  }
  # A street that exists still counts as seen, and one that does not doesn't.
  seen <- .state_street_seen(con, "relaxed_inputs", "custom_addresses")$diagnostics$input_id
  expect_setequal(seen, 1:6)
  # End to end: the address is found, and a wrong number is never accepted.
  r <- gnaf_match(c("10 Main Road, Milton QLD", "55 Main Road, Milton QLD"), con, cache = FALSE, verbose = FALSE)
  expect_identical(r$address_detail_pid[1L], "SAME")
  expect_false(r$action[2L] %in% c("accept", "accept_with_changes"))
})

test_that("an input with only a state or suburb is not scored against the whole state", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  suppressMessages(gnaf_add(con, data.table::data.table(
    address_detail_pid = "P1", address_label = "10 MAIN ROAD, MILTON QLD 4064", number_first = 10L,
    street_name = "MAIN", street_type = "ROAD", locality_name = "MILTON", state = "QLD", postcode = 4064L)))
  inputs <- address_parse(c("QLD", "Milton QLD", "10 Main Road, Milton QLD", "NSW"))
  inputs[2L, `:=`(in_street_name = NA_character_, in_street_type = NA_character_, in_locality = "MILTON")]
  w <- .default_match_weights()
  expect_equal(is.infinite(.state_score_ceiling(inputs, w)), c(FALSE, FALSE, TRUE, FALSE))
  searched <- integer()
  original <- .run_duckdb_score_query
  testthat::local_mocked_bindings(.run_duckdb_score_query = function(con, inputs_tbl, ...) {
    searched <<- c(searched, DBI::dbGetQuery(con, paste("SELECT input_id FROM", inputs_tbl))$input_id)
    original(con, inputs_tbl, ...)
  })
  out <- .match_state_duckdb(con, inputs, 1L, 60L, w, TRUE)
  expect_setequal(searched, 3L)
  expect_identical(out$matches$address_detail_pid, "P1")
  # Seen but not matched where the state has addresses; not seen where it has none.
  expect_setequal(out$diagnostics[retained_count == 0L, input_id], 1:2)
  # A cutoff such an input can reach is still searched.
  searched <- integer()
  low <- .match_state_duckdb(con, inputs[1:2], 1L, 10L, w, TRUE)
  expect_setequal(searched, 1:2)
  expect_setequal(low$matches$input_id, 1:2)
})
