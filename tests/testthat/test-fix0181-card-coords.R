# Displaced coordinates are not exact in the clone: a site split into rows adds
# positions, and a site that finds no land goes missing.

test_that("the card marks counts of displaced coordinates as estimates", {
  d <- data.frame(
    site = rep(1:3, each = 2L), lat = rep(c(-34.9, -35.2, -33.6), each = 2L),
    lon = rep(c(138.6, 142, 148.2), each = 2L), yield = 1:6 / 2
  )
  r <- hushed(propose_roles(d, detect = FALSE))
  r <- set_role(r, c("lat", "lon"), action = "keep")
  far <- function(lon, lat) lon > 140
  for (hide in c(FALSE, TRUE)) {
    m <- hushed(mask(d, r, seed = 1L, alias_names = hide, coords = list(
      lat = "lat", lon = "lon", by = FALSE, on_land = far
    )))
    cols <- data_card(m)$columns
    names(cols) <- names(d)
    expect_false(cols$lat$n_levels == 3L)
    expect_gt(cols$lat$n_missing, 0L)
    for (cn in c("lat", "lon")) {
      p <- cols[[cn]]$provenance
      expect_identical(
        unlist(p[c("n_levels", "n_missing", "na_share", "zero_share")],
          use.names = FALSE
        ),
        rep("clone_estimate", 4L)
      )
    }
    expect_identical(cols$site$provenance$n_missing, "structure")
  }
})
