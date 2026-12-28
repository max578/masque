# A dropped column is not in the clone: it is never graded HIGH, never blocks a
# writer, and its real name is in no handover file.

screened <- function(action) {
  d <- withr::with_seed(1L, data.frame(
    block = rep(1:3, each = 20L),
    Diagnosis_HIV = factor(c("positive", rep("negative", 59L))),
    yield = round(stats::rnorm(60L, 5), 2)
  ))
  r <- propose_roles(d, mode = "collaborate", detect = FALSE)
  r <- set_role(r, "Diagnosis_HIV", action = action)
  caught(mask(d, r, mode = "collaborate", seed = 1L, alias_names = TRUE))
}

test_that("a dropped column with a one-row label is low and does not block", {
  z <- screened("drop")
  expect_false("masque_high_leakage" %in% z$warnings)
  a <- audit_mask(z$value, print = FALSE)
  i <- a$col == "Diagnosis_HIV"
  expect_identical(a$leakage_class[i], "low")
  expect_identical(a$notes[i], "dropped")

  skip_if_not_installed("yaml")
  dir <- withr::local_tempdir()
  out <- caught(handover(z$value, dir))
  expect_null(out$error)
  held <- vapply(list.files(dir, full.names = TRUE), function(f) {
    any(grepl("Diagnosis_HIV", readLines(f), fixed = TRUE))
  }, logical(1L))
  expect_length(held, 4L)
  expect_false(any(held))
})

test_that("the same column kept in the clone is still HIGH and blocked", {
  z <- screened("alias")
  expect_true("masque_high_leakage" %in% z$warnings)
  expect_error(.gate_release(z$value), class = "masque_blocked_write")
})
