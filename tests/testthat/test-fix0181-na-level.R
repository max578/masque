# A factor may hold NA as a level, as addNA() makes it.

with_na_level <- function(soil = c("clay", "loam", NA)) {
  data.frame(
    block = rep(1:4, each = 6L), soil = addNA(factor(rep(soil, 8L))),
    yield = seq(2, 6, length.out = 24L)
  )
}

test_that("such a column masks, conforms and maps back", {
  d <- with_na_level()
  expect_true(anyNA(levels(d$soil)))
  expect_identical(levels(clean_table(d, quiet = TRUE)$data$soil), levels(d$soil))
  expect_null(caught(conform_table(d))$error)
  for (mode in c("null", "local", "collaborate")) {
    r <- propose_roles(d, mode = mode, detect = FALSE)
    z <- caught(mask(d, r, mode = mode, seed = 1L))
    expect_null(z$error, info = mode)
    expect_null(caught(apply_recipe(d, recipe(z$value)))$error, info = mode)
  }
  z <- caught(mask_set(list(a = d, b = d), seed = 1L, quiet = TRUE))
  expect_null(z$error)
})

test_that("a blank beside the NA level is still trimmed", {
  cl <- clean_table(with_na_level(c(" clay", "loam", NA)), quiet = TRUE)
  expect_identical(cl$level_fixes$soil, c(" clay" = "clay"))
  expect_setequal(stats::na.omit(as.character(cl$data$soil)), c("clay", "loam"))
  expect_identical(sum(is.na(as.character(cl$data$soil))), 8L)
})
