# A column dropped for its personal name stays dropped when the roles table is
# used in another mode, and an owner's own edit of it still wins.

personal_table <- function() {
  withr::with_seed(1L, data.frame(
    block = rep(1:4, each = 15L),
    date_of_birth = as.Date("1960-01-01") + sample.int(12000L, 60L),
    owner_age = stats::rnorm(60L, 50, 9),
    yield = stats::rnorm(60L)
  ))
}

test_that("a personal column stays dropped through a mode change", {
  df <- personal_table()
  modes <- c("local", "null", "collaborate")
  for (from in modes) {
    roles <- propose_roles(df, mode = from, detect = FALSE)
    for (to in setdiff(modes, from)) {
      m <- suppressMessages(suppressWarnings(
        mask(df, roles, mode = to, seed = 1L)
      ))
      expect_identical(
        names(synthetic(m)), c("block", "yield"), info = paste(from, to)
      )
    }
  }
})

test_that("an action the owner set on a personal column survives the change", {
  df <- personal_table()
  roles <- propose_roles(df, mode = "local", detect = FALSE)
  roles <- set_role(roles, "owner_age", action = "scramble")
  m <- suppressMessages(suppressWarnings(
    mask(df, roles, mode = "collaborate", seed = 1L)
  ))
  expect_identical(names(synthetic(m)), c("block", "owner_age", "yield"))
})
