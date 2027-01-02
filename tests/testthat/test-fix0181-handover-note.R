# The handover note says what the analyst holds: random draws for noise columns,
# values close to real ones for scrambled columns.

note_of <- function(mode, ...) {
  r <- propose_roles(iris, mode = mode, detect = FALSE)
  m <- hushed(mask(iris, r, mode = mode, seed = 1L, ...))
  said(.handover_note(m, character()))
}

test_that("a default clone is described as random draws", {
  for (noise in c("summary", "standard")) {
    expect_match(note_of("null", noise = noise), "random draws")
    expect_no_match(note_of("null", noise = noise), "real values of the original")
  }
})

test_that("a collaborate clone is described as close to real values", {
  txt <- note_of("collaborate")
  expect_match(txt, "real values of the original")
  expect_no_match(txt, "random draws")
  expect_no_match(txt, "draws from a summary")
})
