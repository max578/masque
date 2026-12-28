# A name in `alias_names` that no table of a set has stops the call, as it does
# in mask(). A linked key named there keeps its name, with a warning.

named_set <- function() {
  list(
    a = data.frame(
      site = rep(LETTERS[1:6], 3L), hiv_status = rep(1:9, 2L) + 0.5,
      `New trait` = seq_len(18L) / 7, check.names = FALSE
    ),
    b = data.frame(site = LETTERS[1:6], rain = 1:6 + 0.5)
  )
}

named_roles <- function() {
  hushed(lapply(named_set(), propose_roles, detect = FALSE))
}

test_that("a misspelt name stops the call and the near spelling is shown", {
  for (f in list(mask_set, function(...) masque(..., ask = FALSE))) {
    z <- caught(f(
      named_set(), roles = named_roles(), alias_names = "hiv_statuss",
      seed = 1L, quiet = TRUE
    ))
    expect_s3_class(z$error, "masque_bad_alias_names_refusal")
    expect_match(conditionMessage(z$error), "\"hiv_statuss\"", fixed = TRUE)
    expect_match(conditionMessage(z$error), "\"hiv_status\"", fixed = TRUE)
  }
})

test_that("a header as it stands in the file stops the call and names the repair", {
  z <- caught(mask_set(
    named_set(), alias_names = "New trait", seed = 1L, quiet = TRUE
  ))
  expect_s3_class(z$error, "masque_bad_alias_names_refusal")
  expect_match(conditionMessage(z$error), "\"New.trait\"", fixed = TRUE)
})

test_that("a name far from every column is refused without a guess", {
  z <- caught(mask_set(
    named_set(), alias_names = c("blood_pressure", "{x}"), seed = 1L,
    quiet = TRUE
  ))
  expect_s3_class(z$error, "masque_bad_alias_names_refusal")
  expect_no_match(conditionMessage(z$error), "Did you mean")
})

test_that("a value that is not a name or TRUE is refused as in mask()", {
  for (bad in list(NA, 3L)) {
    z <- caught(mask_set(
      named_set(), alias_names = bad, seed = 1L, quiet = TRUE
    ))
    expect_s3_class(z$error, "masque_bad_alias_names_refusal")
  }
})

test_that("the names a set does have are hidden", {
  z <- caught(mask_set(
    named_set(), alias_names = c("hiv_status", "New.trait"), seed = 1L,
    quiet = TRUE
  ))
  expect_null(z$error)
  shown <- names(synthetic(z$value)$a)
  expect_false(any(c("hiv_status", "New.trait", "New trait") %in% shown))
})

test_that("a linked key named in alias_names keeps its name with a warning", {
  z <- caught(mask_set(
    named_set(), alias_names = c("site", "rain"), seed = 1L, quiet = TRUE
  ))
  expect_true("masque_alias_names_linked" %in% z$warnings)
  expect_true("site" %in% names(synthetic(z$value)$a))
  expect_false("rain" %in% names(synthetic(z$value)$b))
})

test_that("alias_names = TRUE keeps the key's name and says nothing", {
  z <- caught(mask_set(
    named_set(), alias_names = TRUE, seed = 1L, quiet = TRUE
  ))
  expect_null(z$error)
  expect_false("masque_alias_names_linked" %in% z$warnings)
  expect_true("site" %in% names(synthetic(z$value)$a))
})

test_that("alias_names passes over the columns that leave the clone", {
  tabs <- named_set()
  tabs$a$plot_id <- sprintf("p%02d", 1:18)
  r <- hushed(lapply(tabs, propose_roles, detect = FALSE))
  expect_identical(r$a$action[r$a$col == "plot_id"], "drop")
  for (hide in list(TRUE, c("plot_id", "rain"))) {
    z <- caught(mask_set(
      tabs, roles = r, alias_names = hide, seed = 1L, quiet = TRUE
    ))
    expect_null(z$error)
    shown <- unlist(lapply(synthetic(z$value), names))
    expect_false(any(c("plot_id", "rain") %in% shown))
  }
})
