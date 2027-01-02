# A number that is coded, linked or grouped on has one exact text form, whatever
# its size and whether it is stored as integer or double.

long_id <- 4000000000000001
short_id <- 4000000001

quiet_tables <- function(m) lapply(synthetic(m), as.data.frame)

test_that("ids of 16 digits keep one code each and map back", {
  for (first in c(long_id, short_id)) {
    d <- data.frame(
      sample_id = rep(first + 0:29, each = 2L),
      y = withr::with_seed(1L, stats::rnorm(60L))
    )
    r <- propose_roles(d, mode = "collaborate", detect = FALSE)
    r <- set_role(r, "sample_id", role = "id", action = "alias")
    m <- mask(d, r, seed = 3L)
    expect_length(unique(synthetic(m)$sample_id), 30L)
    expect_identical(
      as.numeric(unmask(synthetic(m), recipe(m))$sample_id), d$sample_id
    )
  }
})

test_that("a set linked on 16-digit ids joins one row to one row", {
  for (first in c(long_id, short_id)) {
    id <- first + 0:29
    tabs <- list(
      a = data.frame(plot_id = id, x = seq_len(30L) / 7),
      b = data.frame(plot_id = rev(id), z = seq_len(30L) / 9)
    )
    s <- quiet_tables(hushed(mask_set(tabs, seed = 2L)))
    expect_identical(nrow(merge(s$a, s$b, by = "plot_id")), 30L)
  }
})

test_that("sites numbered with 16 digits are moved one by one", {
  for (first in c(long_id, short_id)) {
    d <- data.frame(site = first + 0:1, lat = c(-34, -30), lon = c(138, 145))
    z <- caught(jitter_coordinates(
      d, "lat", "lon", by = "site", on_land = FALSE, seed = 1L
    ))
    expect_identical(z$warnings, character())
    # The sites are 4 degrees apart and each moves 0.18 degrees at most.
    expect_gt(abs(diff(z$value$lat)), 3.6)
  }
})

test_that("trials numbered with 16 digits stay separate strata", {
  for (first in c(long_id, short_id)) {
    trial <- rep(first + 0:1, each = 100L)
    d <- data.frame(
      trial = trial, arm = rep(c("a", "b"), 100L),
      y = withr::with_seed(1L, stats::rnorm(200L)) + 50 * (trial > first)
    )
    r <- propose_roles(d, mode = "local", detect = FALSE)
    r <- set_role(r, "trial", role = "design", action = "keep")
    r <- set_role(r, "arm", role = "treatment")
    r <- set_role(r, "y", role = "outcome")
    s <- synthetic(mask(d, r, mode = "local", conditional = TRUE, seed = 4L))
    gap <- mean(s$y[s$trial > first]) - mean(s$y[s$trial == first])
    expect_equal(gap, 50, tolerance = 0.05)
  }
})

test_that("an integer key joins the same key stored as double", {
  for (ids in list(99991:100010, (1:20) * 100000)) {
    tabs <- list(
      a = data.frame(plot_id = as.integer(ids), x = 1:20 / 7),
      b = data.frame(plot_id = as.numeric(ids), z = 1:20 / 9)
    )
    s <- quiet_tables(hushed(mask_set(tabs, seed = 2L)))
    expect_identical(nrow(merge(s$a, s$b, by = "plot_id")), 20L)
  }
})

test_that("two files that write the key as 100000 and 100000.0 join", {
  dir <- withr::local_tempdir()
  ids <- 99991:100010
  writeLines(
    c("plot_id,x", sprintf("%d,%d", ids, 1:20)), file.path(dir, "a.csv")
  )
  writeLines(
    c("plot_id,z", sprintf("%d.0,%d", ids, 1:20)), file.path(dir, "b.csv")
  )
  s <- quiet_tables(hushed(mask_set(dir, seed = 2L)))
  expect_identical(nrow(merge(s$a, s$b, by = "plot_id")), 20L)
})

test_that("a site number moves alike as integer and as double", {
  at <- function(site) {
    d <- data.frame(site = site, lat = -34, lon = 138)
    out <- jitter_coordinates(
      d, "lat", "lon", by = "site", on_land = FALSE, seed = 1L
    )
    c(out$lat, out$lon)
  }
  expect_identical(at(100000), at(100000L))
  expect_identical(at(100001), at(100001L))
})

test_that("a recipe made on double ids translates the integer table", {
  d <- data.frame(plot = as.numeric(99991:100010), y = 1:20 + 0.5)
  r <- set_role(
    propose_roles(d, detect = FALSE), "plot", role = "id", action = "alias"
  )
  m <- mask(d, r, seed = 3L)
  d$plot <- as.integer(d$plot)
  expect_identical(apply_recipe(d, recipe(m))$plot, synthetic(m)$plot)
})

test_that("the text form of a number is exact and the same in both storages", {
  x <- c(0, -0, 1, -100000, 1e5, 123456789, 2^53, long_id, 1e15, 1e22, 0.1,
         1 / 3, 1e-20, NA, NaN, Inf, -Inf)
  key <- .level_key(x)
  expect_identical(as.numeric(key), x + 0)
  expect_identical(key[1:5], c("0", "0", "1", "-100000", "100000"))
  expect_identical(.level_key(c(-100000L, 100000L, NA)), c("-100000", "100000", NA))
  expect_identical(.level_key(factor(c("b", "a"))), c("b", "a"))
})

# The fixture and the script that made it are in fixtures/.
old_recipe <- function() {
  want <- readRDS(test_path("fixtures", "recipe-0.18.0-expected.rds"))
  want$recipe <- hushed(
    read_recipe(test_path("fixtures", "recipe-0.18.0.rds"))
  )
  want
}

test_that("a recipe written by masque 0.18.0 is read both ways", {
  old <- old_recipe()
  rec <- old$recipe
  expect_identical(rec@masque_version, "0.18.0")
  # The release wrote 100000 in another form.
  expect_true(all(c("1e+05", "2e+05") %in% names(rec@level_maps$rate)))

  coded <- c("plot", "rate", "variety")
  back <- as.data.frame(unmask(old$clone, rec))
  expect_identical(back[coded], old$original[coded])
  forward <- as.data.frame(apply_recipe(old$original, rec))
  expect_identical(forward, old$translated)
  expect_identical(as.data.frame(unmask(forward, rec)), old$original)

  for (col in coded) {
    expect_identical(
      unmask(old$clone[[col]], rec, column = col), old$original[[col]]
    )
  }
  as_int <- old$original
  as_int$rate <- as.integer(as_int$rate)
  expect_equal(apply_recipe(as_int, rec)$rate, old$translated$rate)
  expect_error(unmask(c(100000, 5), rec, column = "rate"), "not in the recipe")
})

test_that("a 0.18.0 clone is audited in the space of the original", {
  old <- old_recipe()
  m <- masque_obj(
    synthetic = data.table::as.data.table(old$clone), recipe = old$recipe,
    mode = "local", audit = NULL
  )
  a <- audit_mask(m, original = old$original, print = FALSE)
  # Codes given in place map back to their own rows. A treatment is compared too.
  joint <- attr(a, "joint")
  expect_s3_class(joint, "data.table")
  codes <- .joint_codes(
    old$original, old$clone, old$recipe, c("plot", "rate", "variety")
  )
  expect_identical(codes$orig, codes$clone)
})

test_that("a planned effect may name a level in its older form", {
  d <- data.frame(
    rate = rep(c(100000, 200000, 300000), 8L), rep = rep(1:8, each = 3L),
    y = withr::with_seed(1L, stats::rnorm(24L, 50))
  )
  r <- propose_roles(d, mode = "local", detect = FALSE)
  r <- set_role(r, "rate", role = "treatment", action = "keep")
  truth <- function(effect) {
    k <- hushed(controls(d, r, control_spec(
      on = "rate", target = "y", strata = "rep", effect = effect, n = 2L,
      seed = 7L
    )))
    k@truth[, c("level", "effect_sd")]
  }
  new <- truth(c("100000" = 0.5))
  expect_identical(new$level, c("100000", "200000", "300000"))
  expect_identical(new$effect_sd, c(0.5, 0, 0))
  expect_identical(truth(c("1e+05" = 0.5)), new)
})
