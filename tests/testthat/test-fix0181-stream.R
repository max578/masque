# The random stream: each table of a set has its own, an unseeded call draws a
# fresh 256-bit key, and under a key the maps do not follow from the numbers.

.st_table <- function(n = 288L) {
  withr::with_seed(20261225, data.frame(
    variety = sprintf("Variety %02d", rep_len(1:72, n)),
    rep = factor(rep_len(1:4, n)),
    yield = stats::rnorm(n, 5, 1),
    height = stats::rnorm(n, 90, 8),
    stringsAsFactors = FALSE
  ))
}

.st_roles <- function(df, mode = "null") {
  r <- quiet_detection(propose_roles(df, mode = mode, detect = FALSE))
  set_role(r, "variety", role = "treatment")
}

.st_mask <- function(seed = NULL, mode = "null", df = .st_table()) {
  suppressWarnings(mask(df, .st_roles(df, mode), mode = mode, seed = seed))
}

.st_set <- function(seed = NULL, mode = "null") {
  tables <- list(first = .st_table(), second = .st_table(), third = .st_table())
  suppressWarnings(mask_set(
    tables, roles = lapply(tables, .st_roles, mode = mode), mode = mode,
    seed = seed, quiet = TRUE
  ))
}

.st_cor <- function(x, y) stats::cor(x, y, method = "spearman")

test_that("tables of a set do not share a stream", {
  band <- 4.5 / sqrt(288)
  for (seed in list(1L, 2L, NULL)) {
    s <- synthetic(.st_set(seed))
    expect_lt(abs(.st_cor(s$first$yield, s$second$yield)), band)
    expect_lt(abs(.st_cor(s$first$yield, s$third$yield)), band)
    expect_lt(abs(.st_cor(s$second$yield, s$third$yield)), band)
  }
})

test_that("two unseeded calls differ while the session's state stands still", {
  set.seed(1)
  before <- .Random.seed
  for (mode in c("null", "local", "collaborate")) {
    a <- .st_mask(mode = mode)
    b <- .st_mask(mode = mode)
    expect_false(identical(synthetic(a)$yield, synthetic(b)$yield), label = mode)
  }
  expect_false(identical(
    recipe(.st_mask())@level_maps$variety, recipe(.st_mask())@level_maps$variety
  ))
  expect_false(identical(
    synthetic(.st_set())$first$yield, synthetic(.st_set())$first$yield
  ))
  expect_identical(.Random.seed, before)
})

test_that("two unseeded jitters differ", {
  df <- data.frame(lat = -34.5, lon = 138.7)
  set.seed(1)
  a <- jitter_coordinates(df, "lat", "lon", on_land = FALSE)
  b <- jitter_coordinates(df, "lat", "lon", on_land = FALSE)
  expect_false(identical(a, b))
})

test_that("an unseeded clone is replayed from its recipe, under any RNG kind", {
  for (mode in c("null", "local", "collaborate")) {
    m <- .st_mask(mode = mode)
    key <- recipe(m)@key
    expect_match(key, "^[0-9a-f]{64}$")
    expect_null(recipe(m)@seed)
    set.seed(99)
    again <- .st_mask(key, mode = mode)
    expect_identical(synthetic(again), synthetic(m), label = mode)
    expect_identical(recipe(again)@level_maps, recipe(m)@level_maps)
    df <- .st_table()
    other <- withr::with_seed(
      1, .st_mask(key, mode = mode, df = df), .rng_kind = "L'Ecuyer-CMRG"
    )
    expect_identical(synthetic(other), synthetic(m), label = mode)
  }
})

test_that("a set is replayed from its bundle, and a table keeps its own key", {
  ms <- .st_set()
  bundle <- recipe(ms)
  expect_match(bundle@key, "^[0-9a-f]{64}$")
  expect_identical(synthetic(.st_set(bundle@key)), synthetic(ms))
  keys <- vapply(bundle@recipes, function(r) r@key, character(1L))
  expect_identical(anyDuplicated(c(bundle@key, keys)), 0L)
  seeded <- recipe(.st_set(7L))
  expect_identical(seeded@seed, 7L)
  expect_identical(seeded@key, character())
})

test_that("under a key a permutation does not follow from the generator state", {
  key <- strrep("ab", 32L)
  res <- with_rng_state(key, {
    before <- .Random.seed
    p <- .draw_perm(72L)
    list(p = p, moved = !identical(before, .Random.seed))
  })
  expect_false(res$moved)
  after_draws <- with_rng_state(key, {
    stats::runif(500L)
    .draw_perm(72L)
  })
  expect_identical(after_draws, res$p)
  expect_identical(sort(res$p), 1:72)
  two <- with_rng_state(key, list(.draw_perm(72L), .draw_perm(72L)))
  expect_false(identical(two[[1L]], two[[2L]]))
  # Every permuting step of the package goes through it.
  steps <- list(
    function() alias_levels(sprintf("v%02d", 1:72), prefix = "a")$map,
    function() permute_levels(sprintf("v%02d", 1:72))$map,
    function() permute_levels(factor(sprintf("v%02d", 1:72)))$map,
    function() permute_levels(as.numeric(1:72))$map,
    function() synthesise_categorical_local(sprintf("v%02d", 1:72))
  )
  for (f in steps) {
    expect_false(with_rng_state(key, {
      before <- .Random.seed
      f()
      !identical(before, .Random.seed)
    }))
  }
  ev <- data.frame(t = as.numeric(rep(5L, 40L)), s = rep(0:1, 20L))
  perm <- function(skip) {
    with_rng_state(key, {
      stats::runif(skip)
      .synthesise_events(
        ev, list(time = "t", status = "s"), NULL, FALSE, 5L
      )$columns$s
    })
  }
  expect_identical(perm(0L), perm(3L))
})

test_that("an integer seed inside a keyed run draws from its own stream", {
  plain <- with_rng_state(3L, .draw_perm(20L))
  expect_identical(plain, withr::with_seed(3L, sample.int(20L)))
  nested <- with_rng_state(strrep("0f", 32L), with_rng_state(3L, .draw_perm(20L)))
  expect_identical(nested, plain)
  expect_identical(withr::with_seed(3L, .draw_perm(20L)), plain)
})

test_that("no step narrows a key to an integer seed", {
  key <- strrep("ab", 32L)
  got <- c(key, .null_seed(key), .link_seed(key), .table_seeds(key, c("a", "b")))
  expect_true(all(grepl("^[0-9a-f]{64}$", got)))
  expect_identical(anyDuplicated(got), 0L)
  states <- lapply(got, function(k) with_rng_state(k, .Random.seed))
  expect_identical(anyDuplicated(states), 0L)
  expect_identical(lengths(states), rep(626L, length(got)))
})

test_that("the coordinate root is as wide as the key", {
  seen <- NULL
  local_mocked_bindings(.site_uniforms = function(root, pair, keys, try) {
    seen <<- root
    matrix(0.5, length(keys), 2L)
  })
  df <- cbind(.st_table(), lat = -34.5, lon = 138.7)
  r <- set_role(.st_roles(df), c("lat", "lon"), role = "covariate", action = "keep")
  m <- suppressWarnings(mask(df, r, coords = list(
    list(lat = "lat", lon = "lon", on_land = FALSE)
  )))
  expect_match(seen, "^[0-9a-f]{64}$")
  expect_false(identical(seen, recipe(m)@key))
})

test_that("a key is redacted in print and shown by reveal_maps()", {
  show <- function(expr) {
    paste(utils::capture.output(expr, type = "message"),
          collapse = "\n")
  }
  m <- .st_mask()
  key <- recipe(m)@key
  expect_false(grepl(key, show(print(recipe(m))), fixed = TRUE))
  expect_false(grepl(key, paste(.redacted_lines(recipe(m)), collapse = "\n"), fixed = TRUE))
  shown <- paste(show(reveal_maps(recipe(m))),
                 paste(utils::capture.output(suppressMessages(reveal_maps(recipe(m)))), collapse = "\n"))
  expect_match(shown, key, fixed = TRUE)
  bundle <- recipe(.st_set())
  expect_false(grepl(bundle@key, paste(.redacted_lines(bundle), collapse = "\n"), fixed = TRUE))
  shown <- paste(show(reveal_maps(bundle)),
                 paste(utils::capture.output(suppressMessages(reveal_maps(bundle))), collapse = "\n"))
  expect_match(shown, bundle@key, fixed = TRUE)
})

test_that("a string that is not a key is refused", {
  for (bad in list("abc", strrep("g", 64L), rep(strrep("a", 64L), 2L), NA_character_)) {
    expect_error(.st_mask(bad), class = "masque_bad_seed_refusal")
  }
})

test_that("without a system random source the call warns and still differs", {
  local_mocked_bindings(.system_entropy = function() NULL)
  df <- .st_table()
  r <- .st_roles(df)
  expect_warning(a <- mask(df, r), class = "masque_weak_key")
  b <- suppressWarnings(mask(df, r))
  expect_false(identical(recipe(a)@key, recipe(b)@key))
  expect_no_warning(mask(df, r, seed = 1L), class = "masque_weak_key")
})
