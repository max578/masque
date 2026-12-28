# unmask() on a set names the tables that the bundle does not know.

test_that("a table that is left out is named in a warning", {
  tabs <- list(
    plots = data.frame(site = rep(LETTERS[1:6], 2L), yield = 1:12 / 3),
    sites = data.frame(site = LETTERS[1:6], rain = 1:6 + 0.5)
  )
  m <- hushed(mask_set(tabs, seed = 1L, quiet = TRUE))
  s <- synthetic(m)
  z <- caught(unmask(list(plots = s$plots, results = s$sites), recipe(m)))
  expect_named(z$value, "plots")
  expect_identical(z$warnings, "masque_unknown_table")
  expect_match(z$texts, "\"results\"", fixed = TRUE)
  expect_identical(caught(unmask(s, recipe(m)))$warnings, character())
  z <- caught(unmask(unname(s), recipe(m)))
  expect_length(z$value, 0L)
  expect_identical(z$warnings, "masque_unknown_table")
})
