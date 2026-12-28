# A value of `on_land` that is not TRUE, FALSE or a function is refused. It
# switched the land test off.

coast <- data.frame(id = 1:3, lat = c(-34.9, -35.2, -33.6), lon = c(138.6, 142, 148.2))

test_that("an invalid on_land stops the call in both functions", {
  r <- hushed(propose_roles(coast, detect = FALSE))
  r <- set_role(r, c("lat", "lon"), action = "keep")
  for (bad in list("yes", "ture", NA, 1, c(TRUE, TRUE), NULL)) {
    expect_error(
      jitter_coordinates(coast, "lat", "lon", on_land = bad, seed = 1L),
      class = "masque_bad_coords_refusal"
    )
    if (is.null(bad)) next
    expect_error(
      mask(coast, r, seed = 1L, coords = list(
        lat = "lat", lon = "lon", on_land = bad
      )),
      class = "masque_bad_coords_refusal"
    )
  }
})

test_that("the text \"FALSE\" of a c() pair and a function still work", {
  r <- hushed(propose_roles(coast, detect = FALSE))
  r <- set_role(r, c("lat", "lon"), action = "keep")
  z <- caught(mask(coast, r, seed = 1L, coords = c(
    lat = "lat", lon = "lon", on_land = FALSE
  )))
  expect_null(z$error)
  out <- jitter_coordinates(
    coast, "lat", "lon", on_land = function(lon, lat) lon > 0, seed = 1L
  )
  expect_false(anyNA(out$lat))
})
