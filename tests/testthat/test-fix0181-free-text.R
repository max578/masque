# Free text that is only shuffled leaves every real string in the clone, so the
# audit grades it medium, as it grades kept text.

noted <- function(mode, action) {
  d <- withr::with_seed(2L, data.frame(
    rep = rep(1:4, 5L),
    note = sprintf("Farmer %s, plot flooded %d", LETTERS[1:20], 1:20),
    y = round(stats::rnorm(20L), 2)
  ))
  r <- propose_roles(d, mode = mode, detect = FALSE)
  r <- set_role(r, "note", role = "text", action = action)
  m <- hushed(mask(d, r, mode = mode, seed = 1L))
  a <- as.data.frame(audit_mask(m, original = d, print = FALSE))
  list(d = d, clone = synthetic(m), row = a[a$col == "note", ])
}

test_that("scrambled free text is medium and the note says why", {
  for (mode in c("null", "collaborate")) {
    z <- noted(mode, "scramble")
    expect_setequal(z$clone$note, z$d$note)
    expect_identical(z$row$leakage_class, "medium", info = mode)
    expect_match(z$row$notes, "every real string", info = mode)
  }
})

test_that("local text stays low, kept text stays medium", {
  expect_identical(noted("local", "scramble")$row$leakage_class, "low")
  expect_identical(noted("collaborate", "keep")$row$leakage_class, "medium")
})
