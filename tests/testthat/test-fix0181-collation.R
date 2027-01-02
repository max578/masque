# A clone rebuilt from its key has the same codes under any collation order, and
# so has a set, a folder and a planned effect under any seed. An integer seed
# keeps the session's order for the codes of one table.

mixed_case <- c("Beta", "alpha", "Zeta", "gamma", "Delta", "epsilon")
hyphens <- c("N-0", "N0", "N 10", "N10", "N_5", "N5")
a_key <- strrep("0123456789abcdef", 4L)

# Share of labels right when the recipe is rebuilt under `collation`.
# `make(seed)` gives the clone, `col` is its coded column.
rebuilt_right <- function(make, col, truth, seed = a_key, collation = "C") {
  shared <- in_collation(word_collation(), hushed(make(seed)))
  again <- in_collation(collation, hushed(make(seed)))
  back <- unmask(synthetic(shared), recipe(again))
  if (S7::S7_inherits(shared, masque_set)) back <- back[["plots"]]
  mean(as.character(back[[col]]) == truth)
}

trial_maker <- function(labels, prepare = identity, action = "alias",
                        mode = "null") {
  d <- data.frame(trt = rep(labels, 10L), y = seq_len(60L) / 7)
  function(seed) {
    x <- prepare(d)
    r <- propose_roles(
      if (is.data.frame(x)) x else x$data, mode = mode, detect = FALSE
    )
    r <- set_role(r, "trt", role = "treatment", action = action)
    mask(x, r, mode = mode, seed = seed)
  }
}

test_that("a key gives the same codes under two collations", {
  for (labels in list(mixed_case, hyphens)) {
    expect_identical(
      rebuilt_right(trial_maker(labels), "trt", rep(labels, 10L)), 1
    )
  }
})

test_that("a key gives the same codes when factor() ordered the levels", {
  truth <- rep(mixed_case, 10L)
  by_factor <- function(d) {
    d$trt <- factor(d$trt)
    d
  }
  by_conform <- function(d) conform_table(d, types = "auto", quiet = TRUE)
  stated <- function(d) {
    d$trt <- factor(d$trt, levels = mixed_case)
    d
  }
  for (prepare in list(by_factor, by_conform, stated)) {
    expect_identical(rebuilt_right(trial_maker(mixed_case, prepare), "trt", truth), 1)
  }
  permuted <- trial_maker(mixed_case, by_factor, "scramble", "local")
  expect_identical(rebuilt_right(permuted, "trt", truth), 1)
})

test_that("an integer seed repeats its codes in one collation order", {
  make <- trial_maker(mixed_case)
  truth <- rep(mixed_case, 10L)
  expect_identical(
    rebuilt_right(make, "trt", truth, 1L, collation = word_collation()), 1
  )
  # Labels of one case sort alike in both orders.
  low <- tolower(mixed_case)
  expect_identical(
    rebuilt_right(trial_maker(low), "trt", rep(low, 10L), 1L), 1
  )
})

test_that("a saved recipe maps back under any collation", {
  m <- in_collation(word_collation(), hushed(trial_maker(mixed_case)(1L)))
  path <- withr::local_tempfile(fileext = ".rds")
  hushed(save_recipe(recipe(m), path))
  back <- in_collation("C", unmask(synthetic(m), hushed(read_recipe(path))))
  expect_identical(as.character(back$trt), rep(mixed_case, 10L))
})

test_that("a factor with a missing level is coded as before", {
  d <- data.frame(trt = addNA(factor(rep(c("b", "A", NA), 10L))), y = 1:30 / 7)
  for (seed in list(1L, a_key)) {
    r <- set_role(
      propose_roles(d, detect = FALSE), "trt", role = "treatment"
    )
    m <- mask(d, r, seed = seed, clean = "off")
    expect_identical(
      as.character(unmask(synthetic(m), recipe(m))$trt), as.character(d$trt)
    )
  }
})

test_that("the keys of a set get the same codes under two collations", {
  farm <- c("Hart", "minnipa", "Zed", "ararat", "Roseworthy", "loxton")
  tabs <- list(
    plots = data.frame(farm = rep(farm, 2L), y = 1:12 / 7),
    farms = data.frame(farm = farm, rain = 1:6 + 0.5)
  )
  make <- function(seed) {
    r <- lapply(tabs, propose_roles, mode = "collaborate", detect = FALSE)
    r <- lapply(r, set_role, "farm", role = "design", action = "alias")
    mask_set(tabs, r, mode = "collaborate", seed = seed, quiet = TRUE)
  }
  for (seed in list(1L, a_key)) {
    expect_identical(rebuilt_right(make, "farm", rep(farm, 2L), seed), 1)
  }
})

test_that("a folder is read in one order, whatever the case of its file names", {
  dir <- withr::local_tempdir()
  site <- sprintf("s%d", 1:8)
  gen <- sprintf("g%d", 1:8)
  tabs <- list(
    plots = data.frame(
      gen = rep(gen, 8L), site = rep(site, each = 8L), y = 1:64 / 7
    ),
    Soil = data.frame(site = site, clay = 1:8 + 0.5),
    quality = data.frame(gen = gen, protein = 1:8 + 0.25)
  )
  for (nm in names(tabs)) {
    utils::write.csv(
      tabs[[nm]], file.path(dir, paste0(nm, ".csv")), row.names = FALSE
    )
  }
  make <- function(seed) {
    r <- lapply(read_set(dir), function(x) {
      r <- propose_roles(x, mode = "collaborate", detect = FALSE)
      set_role(
        r, intersect(c("gen", "site"), names(x)), role = "design",
        action = "alias"
      )
    })
    mask_set(dir, r, mode = "collaborate", seed = seed, quiet = TRUE)
  }
  for (seed in list(1L, a_key)) {
    expect_identical(rebuilt_right(make, "gen", tabs$plots$gen, seed), 1)
  }
})

test_that("one control spec plants one vector under two collations", {
  truth <- function(collation, as_level) {
    in_collation(collation, {
      d <- data.frame(
        gen = as_level(rep(mixed_case, 10L)), rep = rep(1:10, each = 6L),
        y = 50 + sin(1:60)
      )
      r <- propose_roles(d, mode = "local", detect = FALSE)
      r <- set_role(r, "gen", role = "treatment", action = "keep")
      r <- set_role(r, "rep", role = "design", action = "keep")
      r <- set_role(r, "y", role = "outcome", action = "scramble")
      k <- hushed(controls(d, r, control_spec(
        on = "gen", target = "y", strata = "rep", effect = list(sd = 0.5),
        n = 3L, seed = 7L
      )))
      stats::setNames(k@truth$effect_sd, k@truth$level)[mixed_case]
    })
  }
  want <- truth("C", identity)
  expect_identical(truth(word_collation(), identity), want)
  expect_identical(truth(word_collation(), factor), want)
  expect_identical(truth("C", factor), want)
})

test_that("events and conditional draws repeat under a key", {
  both <- function(make) {
    list(in_collation(word_collation(), hushed(make())),
         in_collation("C", hushed(make())))
  }
  events <- both(function() {
    e <- withr::with_seed(1L, data.frame(
      arm = rep(c("Beta", "alpha"), 200L),
      t1 = round(stats::rexp(400L, 1 / 900)) + 1,
      s1 = stats::rbinom(400L, 1L, 0.6)
    ))
    r <- propose_roles(e, mode = "local", detect = FALSE)
    r <- set_role(r, "arm", role = "treatment", action = "keep")
    r <- set_role(r, c("t1", "s1"), role = "outcome", action = "scramble")
    synthetic(mask(
      e, r, mode = "local", seed = a_key, conditional = TRUE,
      events = list(time = "t1", status = "s1")
    ))
  })
  expect_identical(events[[1L]], events[[2L]])

  # A block found at one site only, so that site and block overlap in the fit.
  conditional <- both(function() {
    d <- withr::with_seed(1L, data.frame(
      gen = sample(c("Mace", "bolac", "Scout", "calibre", "Yitpi"), 90L, TRUE),
      site = sample(c("Hart", "ararat", "Minnipa", "cowra"), 90L, TRUE),
      block = sample(c("B1", "a2", "C3"), 90L, TRUE),
      y = round(stats::rnorm(90L, 50, 3), 2)
    ))
    d$block[d$site == "Hart"] <- "h1"
    r <- propose_roles(d, mode = "local", detect = FALSE)
    r <- set_role(r, "gen", role = "treatment", action = "keep")
    r <- set_role(r, c("site", "block"), role = "design", action = "keep")
    r <- set_role(r, "y", role = "outcome", action = "scramble")
    synthetic(mask(d, r, mode = "local", seed = a_key, conditional = TRUE))$y
  })
  expect_equal(conditional[[1L]], conditional[[2L]])
})

test_that("synthesise_geospatial() repeats under two collations", {
  at <- function(collation) {
    in_collation(collation, {
      o <- data.frame(
        env = "A", lat = rep(c(-34.5, -34.51, -34.2), c(20L, 3L, 1L)),
        lon = rep(c(138.6, 138.2, 138.9), c(20L, 3L, 1L))
      )
      synthesise_geospatial(
        o, o, "env", "lat", "lon", list(A = c(lat = -34, lon = 138)), seed = 1L
      )
    })
  }
  expect_identical(at(word_collation()), at("C"))
})
