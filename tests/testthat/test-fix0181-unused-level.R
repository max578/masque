# audit_mask() counts the rows of the levels a column holds. A level left over
# from a filter has none and does not hide a level held by one row.

# One person holds the first diagnosis; "gout" is filtered out and stays a level.
filtered_source <- function() {
  full <- withr::with_seed(3L, data.frame(
    rep = rep(1:4, 11L),
    dx = factor(c("rare", rep(c("asthma", "flu"), 20L), rep("gout", 3L))),
    bp = round(stats::rnorm(44L, 120, 9), 1)
  ))
  full[full$dx != "gout", ]
}

graded_dx <- function(d, action) {
  r <- propose_roles(d, mode = "collaborate", detect = FALSE)
  r <- set_role(r, "dx", action = action)
  out <- withr::local_tempfile(fileext = ".csv")
  hushed(try(
    masque(d, roles = r, mode = "collaborate", out = out, seed = 1L,
           quiet = TRUE),
    silent = TRUE
  ))
  m <- caught(mask(d, r, mode = "collaborate", seed = 1L))
  a <- m$value@audit
  list(
    grade = a$leakage_class[a$col == "dx"], freq = a$freq_min[a$col == "dx"],
    warnings = m$warnings, written = file.exists(out)
  )
}

test_that("a label held by one row is HIGH beside an unused level", {
  d <- filtered_source()
  expect_identical(sum(d$dx == "rare"), 1L)
  expect_identical(sum(d$dx == "gout"), 0L)
  for (action in c("alias", "scramble")) {
    for (x in list(d, droplevels(d))) {
      z <- graded_dx(x, action)
      expect_identical(z$freq, 1L, info = action)
      expect_identical(z$grade, "high", info = action)
      expect_true("masque_high_leakage" %in% z$warnings, info = action)
      expect_false(z$written, info = action)
    }
  }
})

test_that("an unused level alone raises no grade", {
  d <- filtered_source()
  d <- d[d$dx != "rare", ]
  z <- graded_dx(d, "alias")
  expect_identical(z$freq, 20L)
  expect_identical(z$grade, "low")
  expect_true(z$written)
})
