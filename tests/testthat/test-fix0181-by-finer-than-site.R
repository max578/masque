# Groups of `by` are displaced on their own. Where one recorded position falls in
# several groups, their mean lies near the position, so jittering warns.

jitter_360 <- function(by) {
  d <- data.frame(plot = 1:360, trial = "T1", lat = -34.2, lon = 143.6)
  caught(jitter_coordinates(
    d, "lat", "lon", by = by, on_land = FALSE, seed = 5L
  ))
}

test_that("by = 'plot' on one recorded position warns", {
  z <- jitter_360("plot")
  # The premise: the mean of the clone is close to the real position.
  off <- c(mean(z$value$lat) + 34.2, (mean(z$value$lon) - 143.6) * cos(34.2 * pi / 180))
  expect_lt(111.32 * sqrt(sum(off^2)), 2.5)
  expect_identical(z$warnings, "masque_geo_ungrouped")
  expect_match(z$texts, "1 recorded position falls in more than one group")
})

test_that("one group per position says nothing", {
  expect_identical(jitter_360(NULL)$warnings, character())
  expect_identical(jitter_360("trial")$warnings, character())
  expect_identical(jitter_360(FALSE)$warnings, "masque_geo_ungrouped")
})

test_that("mask() warns for sites repeated over years, in every mode", {
  d <- data.frame(
    site = factor(rep(paste0("S", 1:6), each = 20L)),
    year = rep(2001:2020, 6L),
    lat = rep(c(-34, -33, -35, -36, -32.5, -34.5), each = 20L),
    lon = rep(c(143, 144, 145, 143.5, 146, 147), each = 20L),
    yield = withr::with_seed(1L, stats::rnorm(120L, 3))
  )
  for (mode in c("null", "local", "collaborate")) {
    r <- propose_roles(d, mode = mode, detect = FALSE)
    r <- set_role(r, c("lat", "lon"), action = "keep")
    warned_by <- function(by) {
      z <- caught(mask(d, r, mode = mode, seed = 9L, coords = list(
        lat = "lat", lon = "lon", by = by, on_land = FALSE
      )))
      expect_null(z$error)
      grep("position", z$texts[z$warnings == "masque_geo_ungrouped"], value = TRUE)
    }
    expect_match(
      warned_by(c("site", "year")), "6 recorded positions fall in more than one",
      info = mode
    )
    expect_length(warned_by("site"), 0L)
  }
})
