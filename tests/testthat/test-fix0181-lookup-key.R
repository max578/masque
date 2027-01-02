# A key named in `links` is coded in place. In a lookup table each row holds one
# code, so rows in alphabetical order give the codes back: the key is HIGH.

soils <- c("clay", "loam", "sand", "silt")

# Forty plots and a table with one row per soil, the key stored as `type`.
soil_set <- function(type) {
  as_key <- switch(type,
    text = identity,
    factor = factor,
    unused = function(x) factor(x, levels = c(soils, "peat")),
    number = function(x) match(x, soils) + 10L
  )
  plot_soil <- withr::with_seed(21L, sample(soils, 40L, TRUE))
  list(
    plots = data.frame(
      plot = 1:40, soil = as_key(plot_soil),
      y = withr::with_seed(22L, round(stats::rnorm(40L), 2))
    ),
    lookup = data.frame(soil = as_key(soils), note = 1:4)
  )
}

soil_clone <- function(type, mode, links = "soil") {
  tabs <- soil_set(type)
  r <- hushed(lapply(tabs, propose_roles, mode = mode, detect = FALSE))
  r$lookup <- set_role(r$lookup, "note", action = "drop")
  hushed(mask_set(tabs, r, links = links, mode = mode, seed = 6L, quiet = TRUE))
}

soil_grade <- function(m, table) {
  a <- m@audit[[table]]
  a$leakage_class[a$col == "soil"]
}

test_that("row order gives the codes of a text key back", {
  m <- soil_clone("text", "collaborate")
  s <- synthetic(m)
  guess <- stats::setNames(sort(soils), s$lookup$soil)
  expect_identical(
    unname(guess[s$plots$soil]), soil_set("text")$plots$soil
  )
})

test_that("a key named in links is HIGH in a lookup table and not written", {
  for (mode in c("null", "collaborate")) {
    for (type in c("text", "factor", "unused", "number")) {
      m <- soil_clone(type, mode)
      expect_identical(soil_grade(m, "lookup"), "high", info = paste(mode, type))
      expect_identical(soil_grade(m, "plots"), "medium", info = paste(mode, type))
      out <- withr::local_tempdir()
      expect_error(
        hushed(write_set(m, file.path(out, "clone"))), "HIGH"
      )
    }
  }
})

test_that("a key linked as treatment or design keeps its low grade", {
  tabs <- soil_set("text")
  r <- hushed(lapply(tabs, propose_roles, mode = "collaborate", detect = FALSE))
  r <- lapply(r, set_role, "soil", role = "design", action = "alias")
  r$lookup <- set_role(r$lookup, "note", action = "drop")
  for (links in list(NULL, "soil")) {
    m <- hushed(mask_set(
      tabs, r, links = links, mode = "collaborate", seed = 6L, quiet = TRUE
    ))
    expect_identical(soil_grade(m, "lookup"), "low")
  }
})
