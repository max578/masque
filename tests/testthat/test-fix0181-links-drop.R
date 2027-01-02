# `links` keeps a key as codes in a table whose roles drop it, with a warning.

key_tables <- function() {
  id <- sprintf("p%02d", 1:12)
  list(
    a = data.frame(pid = id, hiv = rep(c("neg", "pos"), 6L)),
    b = data.frame(pid = id, age = 40 + 1:12 / 3),
    c = data.frame(pid = rep(id, 2L), wt = 60 + 1:24 / 7)
  )
}

run_keys <- function(drop_a, ...) {
  tabs <- key_tables()
  r <- hushed(lapply(tabs, propose_roles, mode = "collaborate", detect = FALSE))
  r <- lapply(r, set_role, "pid", role = "id", action = "alias")
  if (drop_a) r$a <- set_role(r$a, "pid", role = "id", action = "drop")
  caught(mask_set(tabs, r, mode = "collaborate", seed = 1L, quiet = TRUE, ...))
}

test_that("a drop that `links` overrides raises a warning naming the table", {
  z <- run_keys(TRUE, links = "pid")
  expect_true("pid" %in% names(synthetic(z$value)$a))
  hit <- z$warnings == "masque_link_overrides_drop"
  expect_identical(sum(hit), 1L)
  expect_match(said(z$texts[hit]), "\"pid\".*\"a\"")
})

test_that("without `links`, or without a drop, nothing is said", {
  z <- run_keys(TRUE)
  expect_false("pid" %in% names(synthetic(z$value)$a))
  expect_false("masque_link_overrides_drop" %in% z$warnings)
  z <- run_keys(FALSE, links = "pid")
  expect_false("masque_link_overrides_drop" %in% z$warnings)
  # Dropped by the default for identifiers only: naming the key is the answer.
  z <- caught(mask_set(key_tables(), links = "pid", seed = 1L, quiet = TRUE))
  expect_false("masque_link_overrides_drop" %in% z$warnings)
})
