test_that("a street typo never changes the house number", {
  # Only DAYDREAM can take a typo here; the number 71 must stay as it is.
  set.seed(3)
  out <- replicate(300, gnafr:::.perturb_street_typo("71 DAYDREAM CCT, BURDELL QLD 4818"))
  expect_true(all(startsWith(out, "71 ")))
  expect_true(any(out != "71 DAYDREAM CCT, BURDELL QLD 4818"))
  set.seed(4)
  loc <- replicate(300, gnafr:::.perturb_locality_typo("71 DAYDREAM CCT, BURDELL QLD 4818"))
  expect_true(all(grepl("QLD 4818$", loc)))
})
