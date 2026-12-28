# write_set(overwrite = TRUE) replaces its own files, leaves the others in the
# folder and names them.

written_set <- function(tables) {
  hushed(mask_set(tables, seed = 1L, quiet = TRUE))
}
sites <- data.frame(site = LETTERS[1:6], rain = c(420, 560, 480, 510, 450, 530))

test_that("files the set does not write stay and are named", {
  dir <- withr::local_tempdir()
  old <- file.path(dir, "growers.csv")
  writeLines(c("name", "Smith"), old)
  writeLines("old", file.path(dir, "sites.csv"))
  m <- written_set(list(sites = sites))
  expect_error(write_set(m, dir), "Other files in the folder stay")
  z <- caught(write_set(m, dir, overwrite = TRUE))
  expect_identical(z$warnings, "masque_files_left")
  expect_match(z$texts, "\"growers.csv\"", fixed = TRUE)
  expect_no_match(z$texts, "\"sites.csv\"", fixed = TRUE)
  expect_identical(readLines(old), c("name", "Smith"))
  expect_gt(length(readLines(file.path(dir, "sites.csv"))), 1L)
})

test_that("a file replaced under another case is not named as left", {
  dir <- withr::local_tempdir()
  writeLines("old", file.path(dir, "sites.CSV"))
  m <- written_set(list(sites = sites))
  z <- caught(write_set(m, dir, overwrite = TRUE))
  # Two files where the file system tells the cases apart, else one.
  two <- length(list.files(dir)) == 2L
  expect_identical("masque_files_left" %in% z$warnings, two)
})

test_that("nothing is said when every file is replaced", {
  dir <- withr::local_tempdir()
  m <- written_set(list(sites = sites))
  expect_identical(caught(write_set(m, dir))$warnings, character())
  z <- caught(write_set(m, dir, overwrite = TRUE))
  expect_identical(z$warnings, character())
})
