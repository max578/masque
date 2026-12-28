# clean = "report" changes nothing, so apply_recipe() trims nothing either.

blanked <- function() {
  data.frame(
    block = rep(1:4, each = 6L),
    soil = rep(c(" clay", "clay", "loam"), 8L),
    yield = seq(2, 6, length.out = 24L)
  )
}

run <- function(clean) {
  d <- blanked()
  r <- propose_roles(d, mode = "collaborate", detect = FALSE)
  m <- hushed(mask(d, r, mode = "collaborate", seed = 1L, clean = clean))
  list(d = d, m = m, rec = recipe(m))
}

test_that("a clone made with clean = \"report\" applies to its own table", {
  z <- run("report")
  out <- apply_recipe(z$d, z$rec)
  map <- z$rec@level_maps$soil
  expect_identical(as.character(out$soil), unname(map[z$d$soil]))
  expect_length(unique(as.character(out$soil)), 3L)
  expect_identical(as.character(unmask(out, z$rec)$soil), z$d$soil)
})

test_that("clean = \"auto\" still replays its trims", {
  z <- run("auto")
  out <- apply_recipe(z$d, z$rec)
  expect_length(unique(as.character(out$soil)), 2L)
})
