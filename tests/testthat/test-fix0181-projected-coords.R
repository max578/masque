# `coords` takes decimal degrees. Map coordinates in metres were moved by a few
# centimetres to two metres, so they are refused, and no advice leads there.

metres <- function() {
  withr::with_seed(1L, data.frame(
    easting = 280000 + round(stats::runif(12L, 0, 9e4), 1),
    northing = 6130000 + round(stats::runif(12L, 0, 9e4), 1),
    y = stats::rnorm(12L)
  ))
}

kept <- function(d) {
  r <- propose_roles(d, mode = "collaborate", detect = FALSE)
  set_role(r, setdiff(names(d), "y"), action = "keep")
}

test_that("coordinates that are not degrees are refused", {
  d <- metres()
  for (on_land in c(TRUE, FALSE)) {
    z <- caught(mask(d, kept(d), seed = 1L, coords = list(
      lat = "northing", lon = "easting", on_land = on_land
    )))
    expect_s3_class(z$error, "masque_bad_coords_refusal")
    expect_match(conditionMessage(z$error), "decimal degrees")
  }
  expect_error(
    jitter_coordinates(d, "northing", "easting", on_land = FALSE),
    class = "masque_bad_coords_refusal"
  )
  # A latitude and a longitude given the wrong way round.
  swapped <- data.frame(a = c(138.6, 142), b = c(-34.9, -35.2))
  expect_error(
    jitter_coordinates(swapped, "a", "b", on_land = FALSE),
    class = "masque_bad_coords_refusal"
  )
})

test_that("degrees at the ends of their range, and missing ones, are moved", {
  d <- data.frame(lat = c(-89, 45, NA), lon = c(180, -180, 10))
  out <- jitter_coordinates(d, "lat", "lon", on_land = FALSE, seed = 1L)
  expect_identical(is.na(out$lat), c(FALSE, FALSE, TRUE))
  expect_true(all(out$lat[1:2] != d$lat[1:2]))
})

test_that("the stop for a kept easting does not advise coords", {
  z <- caught(mask(metres(), kept(metres()), seed = 1L))
  expect_s3_class(z$error, "masque_unmasked_coords")
  said <- conditionMessage(z$error)
  expect_no_match(said, "coords = list", fixed = TRUE)
  expect_match(said, "decimal degrees")
  expect_match(said, "action = \"drop\"", fixed = TRUE)
})

test_that("the stop for a kept latitude still does", {
  g <- data.frame(lat = -34 - (1:12) / 10, lon = 139 + (1:12) / 10,
                  y = metres()$y)
  z <- caught(mask(g, kept(g), seed = 1L))
  expect_match(conditionMessage(z$error), "coords = list", fixed = TRUE)
  expect_no_match(conditionMessage(z$error), "decimal degrees")
  # Both kinds in one table get both pieces of advice.
  z <- caught(mask(cbind(g, metres()[1:2]), kept(cbind(g, metres()[1:2]))))
  expect_match(conditionMessage(z$error), "coords = list", fixed = TRUE)
  expect_match(conditionMessage(z$error), "decimal degrees")
})
