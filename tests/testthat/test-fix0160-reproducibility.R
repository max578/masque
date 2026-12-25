# A table with no grained column must clone byte for byte as it did before
# grain synthesis: no extra draws, no reordering.

.repro_fixture <- function() {
  withr::with_seed(20261030L, {
    n <- 72L
    df <- data.frame(
      trial = rep(sprintf("T%d", 1:4), each = 18L),
      rep = rep(rep(1:3, each = 6L), 4L),
      genotype = rep(sprintf("G%d", 1:6), 12L),
      yield = round(stats::rnorm(n, 4, 0.6), 3),
      height = round(stats::rnorm(n, 90, 7), 1),
      count = stats::rpois(n, 12),
      soil_n = round(stats::runif(n, 5, 40), 2),
      texture = sample(c("clay", "loam", "sand"), n, TRUE),
      sown = as.Date("2024-05-01") + sample(0:30, n, TRUE),
      stringsAsFactors = FALSE
    )
    df$height[c(3, 17, 40)] <- NA
    df$texture[c(5, 60)] <- NA
    df
  })
}

.repro_roles <- function(df, mode) {
  r <- suppressWarnings(propose_roles(df, mode = mode, detect = FALSE))
  r <- set_role(r, c("trial", "rep"), role = "design", action = "keep")
  r <- set_role(r, "genotype", role = "treatment",
                action = if (mode == "collaborate") "alias" else "keep")
  r <- set_role(r, "yield", role = "outcome", action = "scramble")
  r <- set_role(r, c("height", "count", "soil_n"), role = "covariate",
                action = "scramble")
  r <- set_role(r, "texture", role = "covariate",
                action = if (mode == "collaborate") "alias" else "scramble")
  r <- set_role(r, "sown", role = "date", action = "scramble")
  r
}

# Text form of a clone, doubles at 10 significant digits.
.repro_canon <- function(m) {
  syn <- as.data.frame(synthetic(m))
  cols <- vapply(names(syn), function(nm) {
    x <- syn[[nm]]
    v <- if (is.double(x) && !inherits(x, "Date")) {
      sprintf("%.10g", x)
    } else {
      as.character(x)
    }
    paste(nm, paste(class(x), collapse = "/"), paste(v, collapse = ","),
          sep = "|")
  }, character(1))
  maps <- recipe(m)@level_maps
  map_txt <- vapply(names(maps), function(nm) {
    paste(nm, paste(names(maps[[nm]]), maps[[nm]], sep = "=", collapse = ","),
          sep = "|")
  }, character(1))
  digest::digest(paste(c(cols, map_txt), collapse = "\n"), algo = "sha256",
                 serialize = FALSE)
}

test_that("a table with no grained column clones as with grain = FALSE", {
  df <- .repro_fixture()
  for (mode in c("local", "collaborate")) {
    roles <- .repro_roles(df, mode)
    expect_length(.detect_grain(df, roles), 0L)
    for (cond in c(FALSE, TRUE)) {
      key <- sprintf("%s_%s", mode, cond)
      m <- suppressWarnings(suppressMessages(mask(
        df, roles, mode = mode, seed = 1L, conditional = cond
      )))
      expect_length(recipe(m)@grain, 0L)
      m0 <- suppressWarnings(suppressMessages(mask(
        df, roles, mode = mode, seed = 1L, conditional = cond, grain = FALSE
      )))
      expect_identical(synthetic(m), synthetic(m0), label = key)
      expect_identical(recipe(m)@level_maps, recipe(m0)@level_maps,
                       label = key)
    }
  }
})

test_that("on the recording platform the clones match their recorded digests", {
  skip_on_cran()
  skip_unless_digest_platform()
  # Re-taken in 0.18.1, when the copula was scaled to variance 1. Without that
  # line the 0.18.0 digests held.
  base <- c(
    local_FALSE =
      "af9117d3adfbe36d9629f506bece9b4ca0cc3b8d743d1060790d46456b0a63da",
    local_TRUE =
      "a931290be2a5a6d2a464fc21c6f8670e0345f606b4ddb6438380654926d70bf4",
    collaborate_FALSE =
      "b66f6088b0fb844416073c62f608e9c056481fcceb7565d036f38162b5e11dbb",
    collaborate_TRUE =
      "0fa4227512cbeb08c4640585fc3ed1eafe21b9ce484c0adb1a1e2792b78fc006"
  )
  df <- .repro_fixture()
  for (mode in c("local", "collaborate")) {
    roles <- .repro_roles(df, mode)
    for (cond in c(FALSE, TRUE)) {
      key <- sprintf("%s_%s", mode, cond)
      m <- suppressWarnings(suppressMessages(mask(
        df, roles, mode = mode, seed = 1L, conditional = cond
      )))
      expect_identical(.repro_canon(m), base[[key]], label = key)
    }
  }
})
