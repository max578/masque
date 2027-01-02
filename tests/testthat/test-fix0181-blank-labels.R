# A blank label, the empty string a blank CSV cell becomes, is a label like
# any other: it is aliased or permuted, and it maps forward and back.

# A block trial whose treatment has a blank label, written to CSV and read
# back as a user would read it.
blank_label_table <- function(as_factor = FALSE) {
  path <- withr::local_tempfile(fileext = ".csv")
  src <- data.frame(
    block = rep(1:4, each = 10L),
    trt = rep(c("", "low", "mid", "high"), 10L),
    yield = round(4 + sin(seq_len(40L)), 2)
  )
  utils::write.csv(src, path, row.names = FALSE)
  d <- utils::read.csv(path)
  if (as_factor) {
    d$trt <- factor(d$trt)
  }
  d
}

# Roles with the treatment's action stated, so no test rests on detection.
blank_label_roles <- function(d, mode, action) {
  r <- propose_roles(d, mode = mode, detect = FALSE)
  set_role(r, "trt", role = "treatment", action = action)
}

# TRUE when two label vectors split the rows into the same groups.
same_groups <- function(a, b) {
  identical(match(a, a), match(b, b))
}

test_that("read.csv() leaves a blank treatment cell as an empty string", {
  d <- blank_label_table()
  expect_identical(sum(d$trt == ""), 10L)
  expect_false(anyNA(d$trt))
})

test_that("a blank treatment label is aliased, not lost, in the clone", {
  for (md in c("null", "collaborate")) {
    for (fac in c(FALSE, TRUE)) {
      d <- blank_label_table(as_factor = fac)
      m <- mask(d, blank_label_roles(d, md, "alias"), mode = md, seed = 1L,
                quiet = TRUE)
      s <- synthetic(m)
      where <- paste(md, if (fac) "factor" else "character")
      expect_identical(is.na(s$trt), is.na(d$trt), info = where)
      expect_true(
        same_groups(as.character(s$trt), as.character(d$trt)),
        info = where
      )
      expect_false(any(as.character(s$trt) %in% d$trt), info = where)
    }
  }
})

test_that("the default route keeps the missing cells of the source", {
  d <- blank_label_table()
  d$trt[3L] <- NA
  m <- mask(d, propose_roles(d), seed = 1L, quiet = TRUE)
  s <- synthetic(m)
  expect_identical(is.na(s$trt), is.na(d$trt))
})

test_that("a blank label maps forward and back through the recipe", {
  for (md in c("null", "collaborate")) {
    for (fac in c(FALSE, TRUE)) {
      d <- blank_label_table(as_factor = fac)
      m <- mask(d, blank_label_roles(d, md, "alias"), mode = md, seed = 1L,
                quiet = TRUE)
      rec <- recipe(m)
      where <- paste(md, if (fac) "factor" else "character")
      fwd <- apply_recipe(d, rec)
      expect_identical(
        as.character(fwd$trt), as.character(synthetic(m)$trt),
        info = where
      )
      back <- unmask(fwd, rec)
      expect_identical(as.character(back$trt), as.character(d$trt),
                       info = where)
      expect_identical(
        as.character(unmask(synthetic(m), rec)$trt), as.character(d$trt),
        info = where
      )
    }
  }
})

test_that("apply_recipe() then unmask() returns a table with blank labels", {
  d <- blank_label_table()
  m <- mask(d, blank_label_roles(d, "collaborate", "alias"),
            mode = "collaborate", seed = 1L, quiet = TRUE)
  rec <- recipe(m)
  expect_identical(as.data.frame(unmask(apply_recipe(d, rec), rec)), d)
})

test_that("a scrambled treatment keeps its blank label in local mode", {
  for (fac in c(FALSE, TRUE)) {
    d <- blank_label_table(as_factor = fac)
    m <- mask(d, blank_label_roles(d, "local", "scramble"), mode = "local",
              seed = 2L, quiet = TRUE)
    s <- synthetic(m)
    rec <- recipe(m)
    where <- if (fac) "factor" else "character"
    expect_identical(is.na(s$trt), is.na(d$trt), info = where)
    expect_setequal(as.character(s$trt), as.character(d$trt))
    expect_true(
      same_groups(as.character(s$trt), as.character(d$trt)),
      info = where
    )
    back <- unmask(apply_recipe(d, rec), rec)
    expect_identical(as.character(back$trt), as.character(d$trt),
                     info = where)
  }
})

test_that("the audit of a scrambled column does not move with the label", {
  d <- blank_label_table()
  named <- d
  named$trt[named$trt == ""] <- "none"
  audit_row <- function(x) {
    m <- mask(x, blank_label_roles(x, "local", "scramble"), mode = "local",
              seed = 2L, quiet = TRUE)
    a <- as.data.frame(audit_mask(m, original = x, print = FALSE))
    a[a$col == "trt", c("same_row_pct", "baseline_pct", "excess_pct")]
  }
  expect_identical(audit_row(d), audit_row(named))
})

test_that("a blank design label is aliased in collaborate mode", {
  d <- blank_label_table()
  d$field <- rep(c("", "north", "south", "east"), each = 10L)
  r <- propose_roles(d, mode = "collaborate", detect = FALSE)
  r <- set_role(r, "field", role = "design", action = "alias")
  m <- mask(d, r, mode = "collaborate", seed = 1L, quiet = TRUE)
  s <- synthetic(m)
  expect_false(anyNA(s$field))
  expect_true(same_groups(s$field, d$field))
  back <- unmask(apply_recipe(d, recipe(m)), recipe(m))
  expect_identical(back$field, d$field)
})

test_that("a blank label of a linked key has one alias across a set", {
  a <- blank_label_table()
  b <- a[rev(seq_len(nrow(a))), ]
  rownames(b) <- NULL
  sm <- mask_set(list(a = a, b = b), links = "trt", quiet = TRUE, seed = 1L)
  sa <- synthetic(sm)$a
  sb <- synthetic(sm)$b
  expect_false(anyNA(sa$trt))
  expect_false(anyNA(sb$trt))
  expect_identical(unique(sa$trt[a$trt == ""]), unique(sb$trt[b$trt == ""]))
  expect_length(unique(sa$trt[a$trt == ""]), 1L)
})

test_that("alias_levels() and permute_levels() map the empty string", {
  x <- c("", "a", NA, "b", "", "a")
  for (v in list(x, factor(x))) {
    al <- masque:::alias_levels(v, prefix = "p_")
    expect_identical(is.na(al$x), is.na(x))
    expect_true(same_groups(as.character(al$x), x))
    withr::local_seed(4L)
    pm <- masque:::permute_levels(v)
    expect_identical(is.na(pm$x), is.na(x))
    expect_true(same_groups(as.character(pm$x), x))
  }
})

test_that("a blank label held by one row does not stop a conditional clone", {
  df <- data.frame(
    site = rep(c("P", "Q", "R"), each = 20L),
    block = paste0("b", rep(1:15, each = 4L)),
    variety = rep(c("A", "B", "C", "D", "E"), 12L),
    yield = round(5 + sin(seq_len(60L) * 1.9), 2), stringsAsFactors = FALSE
  )
  df$block[1L] <- ""
  for (mode in c("collaborate", "local")) {
    r <- propose_roles(df, mode = mode, detect = FALSE)
    m <- suppressWarnings(
      mask(df, r, mode = mode, seed = 1L, conditional = TRUE)
    )
    expect_false(anyNA(synthetic(m)$yield), label = mode)
  }
})
