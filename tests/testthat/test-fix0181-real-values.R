# A scrambled number is a real value or close to one, and related columns keep
# their relation, so real pairs can sit in rows the whole-row check passes. The
# owner is told whenever a clone that may be shared holds such a column.

patients <- function(seed = 1L) {
  withr::with_seed(seed, {
    marker <- round(stats::rnorm(200L, 50, 10), 2)
    data.frame(
      ill = as.integer(marker > 50), marker = marker,
      sex = stats::rbinom(200L, 1L, 0.5), age = round(stats::rnorm(200L, 50, 12))
    )
  })
}

collab <- function(d, ...) {
  r <- propose_roles(d, mode = "collaborate", detect = FALSE)
  r <- set_role(r, names(d), role = "covariate", action = "scramble")
  caught(masque::mask(d, r, mode = "collaborate", seed = 99L, ...))
}

test_that("real pairs the whole-row check cannot see come with a warning", {
  d <- patients()
  z <- collab(d)
  clone <- synthetic(z$value)
  ill <- clone[clone$ill == 1, ]
  real <- round(ill$marker, 2) %in% d$marker[d$ill == 1]
  expect_gt(mean(real), 0.9)
  j <- attr(audit_mask(z$value, print = FALSE), "joint")
  expect_identical(j$leakage_class[j$check == "whole_row"], "low")
  expect_true("masque_real_values" %in% z$warnings)
  expect_match(recipe(z$value)@warnings, "marker, sex, age", all = FALSE)
})

test_that("the default and local modes do not raise it", {
  d <- patients()
  for (mode in c("null", "local")) {
    r <- propose_roles(d, mode = mode, detect = FALSE)
    z <- caught(masque::mask(d, r, mode = mode, seed = 99L))
    expect_false("masque_real_values" %in% z$warnings)
  }
})

test_that("a scrambled number in a default clone raises it", {
  r <- propose_roles(patients(), detect = FALSE)
  r <- set_role(r, "marker", role = "covariate", action = "scramble")
  z <- caught(masque::mask(patients(), r, seed = 99L))
  expect_true("masque_real_values" %in% z$warnings)
})

test_that("noise on every number clears it", {
  r <- propose_roles(patients(), mode = "collaborate", detect = FALSE)
  r <- set_role(r, names(patients()), role = "covariate", action = "noise")
  z <- caught(masque::mask(patients(), r, mode = "collaborate", seed = 99L))
  expect_false("masque_real_values" %in% z$warnings)
})

test_that("a set raises it once and names the tables", {
  tabs <- list(visit = patients(1L), lab = patients(2L))
  roles <- lapply(tabs, propose_roles, mode = "collaborate", detect = FALSE)
  z <- caught(masque::mask_set(tabs, roles = roles, mode = "collaborate", seed = 99L))
  expect_identical(sum(z$warnings == "masque_real_values"), 1L)
  expect_warning(
    suppressWarnings(
      masque::mask_set(tabs, roles = roles, mode = "collaborate", seed = 99L),
      classes = "masque_table_not_linked"
    ),
    "visit \\(.*lab \\(", class = "masque_real_values"
  )
})
