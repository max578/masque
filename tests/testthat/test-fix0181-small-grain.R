# A value shared by all rows of a unit, with fewer than five units, is readable
# in a collaborate clone. The warning says so and the audit grades it medium.

few_sites <- function(k = 4L) {
  site <- rep(seq_len(k), each = 30L)
  withr::with_seed(131L, data.frame(
    site = factor(paste0("S", site)),
    rain = c(311, 427, 506, 388, 290, 460)[site],
    soil = c("clay", "loam", "sand", "silt", "peat", "chalk")[site],
    yield = round(stats::rnorm(30L * k, 3, 0.5), 2)
  ))
}

mask_sites <- function(d, mode = "collaborate", rain = "scramble", ...) {
  r <- propose_roles(d, mode = mode, detect = FALSE)
  r <- set_role(r, "rain", role = "covariate", action = rain)
  caught(mask(d, r, mode = mode, seed = 1L, ...))
}

grade_of <- function(m, col, field = "leakage_class") {
  a <- as.data.frame(audit_mask(m, print = FALSE))
  a[[field]][a$col == col]
}

test_that("four sites: the real values show, the warning says so, grade medium", {
  d <- few_sites()
  z <- mask_sites(d)
  clone <- synthetic(z$value)
  expect_true(all(vapply(unique(d$rain), function(v) {
    any(abs(clone$rain - v) <= 1)
  }, logical(1L))))
  hit <- z$warnings == "masque_grain_small_units"
  expect_true(any(hit))
  text <- said(z$texts[hit])
  expect_match(text, "still shows the few real values of rain")
  expect_no_match(text, "would disclose")
  expect_identical(grade_of(z$value, "rain"), "medium")
  expect_match(grade_of(z$value, "rain", "notes"), "few real values")
  # Medium is reported and does not stop the write.
  expect_no_error(.gate_release(z$value))
})

test_that("codes, noise and larger grains are not graded for it", {
  z <- mask_sites(few_sites())
  expect_identical(grade_of(z$value, "soil"), "low")
  n <- mask_sites(few_sites(), rain = "noise")
  expect_identical(grade_of(n$value, "rain"), "low")
  six <- mask_sites(few_sites(6L))
  expect_false("masque_grain_small_units" %in% six$warnings)
  expect_no_match(grade_of(six$value, "rain", "notes"), "few real values")
})

test_that("three real values over six units show too, and are medium", {
  d <- few_sites(6L)
  # One rainfall per region of two sites.
  d$rain <- c(312.5, 455.1, 610.3)[rep(1:3, each = 60L)]
  z <- mask_sites(d)
  hit <- z$warnings == "masque_grain_small_units"
  expect_identical(sum(hit), 1L)
  expect_match(said(z$texts[hit]),
               "still shows roughly the few real values of rain")
  expect_identical(grade_of(z$value, "rain"), "medium")
  expect_match(grade_of(z$value, "rain", "notes"), "few real values")
  # The clone keeps the grain: one value per site.
  clone <- synthetic(z$value)
  expect_identical(length(unique(paste(clone$site, clone$rain))), 6L)

  quiet <- mask_sites(d, rain = "noise")
  expect_false("masque_grain_small_units" %in% quiet$warnings)
  expect_identical(grade_of(quiet$value, "rain"), "low")
  d$rain <- as.integer(d$rain > 400)
  flag <- mask_sites(d)
  expect_false("masque_grain_small_units" %in% flag$warnings)
  expect_identical(grade_of(flag$value, "rain"), "low")
})

test_that("grain = FALSE shows the same values and gets the same grade", {
  z <- mask_sites(few_sites(), grain = FALSE)
  expect_identical(grade_of(z$value, "rain"), "medium")
})
