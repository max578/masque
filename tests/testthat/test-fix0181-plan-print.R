# The printed tally of a plan counts every column of its roles table.

test_that("text and other columns are counted", {
  d <- data.frame(
    block = rep(1:4, 5L), note = sprintf("Plot %d was flooded", 1:20),
    yield = 1:20 / 7
  )
  d$raw <- as.list(1:20)
  r <- hushed(propose_roles(d, detect = FALSE))
  expect_true(all(c("text", "other") %in% r$role))
  txt <- said(cli::cli_fmt(print(masque_plan(r))))
  counts <- regmatches(txt, regexpr("Roles: .*? \\S+ Conditional", txt, perl = TRUE))
  expect_match(counts, "1 text")
  expect_match(counts, "1 other")
  expect_identical(
    sum(as.integer(regmatches(counts, gregexpr("[0-9]+", counts))[[1L]])), 4L
  )
})
