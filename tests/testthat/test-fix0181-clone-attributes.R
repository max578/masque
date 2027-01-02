# A clone holds no data.table index, key or table attribute of its source,
# and each column keeps only its class, levels, time zone and units.

# A trial of 120 plots with no random draw in it.
clone_source <- function() {
  n <- 120L
  data.frame(
    block = factor(rep(1:4, n / 4L)),
    variety = factor(rep(sprintf("v%d", 1:6), each = n / 6L)),
    yield = round(4 + sin(seq_len(n) * 1.7) / 2, 3),
    age = round(50 + 30 * cos(seq_len(n) * 2.3))
  )
}

# The same trial as a data.table that was filtered once, which leaves an
# index on `yield` and on `age` without the user asking for one.
indexed_source <- function() {
  d <- data.table::as.data.table(clone_source())
  d[yield == d$yield[1L]]
  d[age == d$age[1L]]
  d
}

# Roles from the column names alone, so no test rests on detection.
clone_roles <- function(d, mode) {
  propose_roles(d, mode = mode, detect = FALSE)
}

clone_of <- function(d, mode, ...) {
  synthetic(mask(d, clone_roles(d, mode), mode = mode, seed = 1L,
                 quiet = TRUE, ...))
}

# The clone with every column kept. mask() warns that nothing is masked.
kept_clone <- function(d) {
  r <- set_role(clone_roles(d, "local"), names(d), action = "keep")
  m <- suppressWarnings(
    mask(d, r, mode = "local", seed = 1L, quiet = TRUE,
         allow_kept_outcome = TRUE),
    classes = "masque_all_keep"
  )
  synthetic(m)
}

# Table attributes beyond those every data.table has.
extra_table_attributes <- function(x) {
  setdiff(
    names(attributes(x)),
    c("names", "row.names", "class", ".internal.selfref")
  )
}

# Column attributes beyond class, levels, time zone and units, as "col:attr".
extra_column_attributes <- function(x) {
  extra <- lapply(x, function(v) {
    setdiff(names(attributes(v)), c("class", "levels", "tzone", "units"))
  })
  as.character(unlist(Map(
    function(col, at) paste0(col, ":", at),
    names(extra)[lengths(extra) > 0L], extra[lengths(extra) > 0L]
  )))
}

# A recipient's estimate of a real column: the clone's sorted values laid out
# in the order a carried index gives, or the clone's own values with no index.
index_estimate <- function(clone, col) {
  ord <- attr(attr(clone, "index", exact = TRUE), paste0("__", col),
              exact = TRUE)
  if (is.null(ord)) {
    return(clone[[col]])
  }
  est <- numeric(nrow(clone))
  est[as.integer(ord)] <- sort(clone[[col]])
  est
}

test_that("a filter leaves an index that holds the order of the column", {
  d <- indexed_source()
  expect_setequal(names(attributes(attr(d, "index"))), c("__yield", "__age"))
  expect_identical(as.integer(attr(attr(d, "index"), "__yield")),
                   order(d$yield))
})

test_that("the clone of an indexed data.table carries no index", {
  for (md in c("null", "local", "collaborate")) {
    s <- clone_of(indexed_source(), md)
    expect_null(attr(s, "index", exact = TRUE), info = md)
    expect_identical(extra_table_attributes(s), character(), info = md)
  }
})

test_that("an index on the source says nothing about the real column", {
  for (md in c("null", "local", "collaborate")) {
    d <- indexed_source()
    s <- clone_of(d, md)
    rho <- stats::cor(index_estimate(s, "yield"), d$yield,
                      method = "spearman")
    expect_lt(abs(rho), 0.5, label = paste(md, "rank correlation"))
  }
})

test_that("a data.table filter on the clone finds the clone's own rows", {
  for (md in c("null", "local", "collaborate")) {
    s <- clone_of(indexed_source(), md)
    values <- unique(s$age)[1:10]
    by_filter <- vapply(values, function(z) nrow(s[age == z]), integer(1))
    by_count <- vapply(values, function(z) sum(s$age == z), integer(1))
    expect_identical(by_filter, by_count, info = md)
  }
})

test_that("the clone of a keyed data.table has no key", {
  for (md in c("null", "local", "collaborate")) {
    d <- data.table::as.data.table(clone_source())
    data.table::setkey(d, age)
    s <- clone_of(d, md)
    expect_null(data.table::key(s), info = md)
    expect_identical(extra_table_attributes(s), character(), info = md)
  }
})

test_that("no table attribute of a data.table reaches the clone", {
  for (md in c("null", "local", "collaborate")) {
    d <- data.table::as.data.table(clone_source())
    data.table::setkey(d, variety)
    d[yield == d$yield[1L]]
    data.table::setattr(d, "source_file", "/ward/trial_2024.csv")
    data.table::setattr(d, "raw_yield", d$yield)
    data.table::setattr(d, "na.action",
                        structure(c(MRN0003 = 3L), class = "omit"))
    expect_setequal(
      extra_table_attributes(d),
      c("sorted", "index", "source_file", "raw_yield", "na.action")
    )
    s <- clone_of(d, md)
    expect_identical(extra_table_attributes(s), character(), info = md)
    expect_identical(class(s), c("data.table", "data.frame"), info = md)
  }
})

test_that("the rows na.omit() removed are not named in the clone", {
  d <- clone_source()
  rownames(d) <- sprintf("MRN%04d", seq_len(nrow(d)))
  d$yield[c(3L, 9L)] <- NA
  d <- stats::na.omit(d)
  expect_identical(names(attr(d, "na.action")), c("MRN0003", "MRN0009"))
  for (md in c("null", "local", "collaborate")) {
    s <- clone_of(d, md)
    expect_null(attr(s, "na.action", exact = TRUE), info = md)
    expect_identical(extra_table_attributes(s), character(), info = md)
    expect_identical(rownames(s), as.character(seq_len(nrow(d))), info = md)
  }
})

# The trial with the mean and SD scale() stores, variable and value labels,
# a comment and contrasts: an attribute on a column of each storage type.
labelled_source <- function() {
  d <- clone_source()
  n <- nrow(d)
  attr(d$yield, "scaled:center") <- mean(d$yield)
  attr(d$yield, "scaled:scale") <- stats::sd(d$yield)
  attr(d$age, "label") <- "Age at surgery, ward 4"
  d$block <- structure(d$block, comment = "randomised by the trial nurse")
  d$score <- structure(seq_len(n) %% 12L,
                       labels = c(none = 0L, severe = 11L))
  d$wet <- structure(rep(c(TRUE, FALSE, TRUE), n / 3L),
                     label = "Irrigated, north paddock")
  d$soil <- structure(rep(c("clay", "loam", "sand", "silt", "peat"), n / 5L),
                      label = "Soil at the home farm")
  d$grade <- structure(factor(rep(c("a", "b", "c"), n / 3L)),
                       comment = "graded by the ward clerk")
  stats::contrasts(d$grade) <- stats::contr.sum(3L)
  d$sown <- structure(as.Date("2021-05-01") + (seq_len(n) * 7L) %% 90L,
                      label = "Sown, north paddock")
  d
}

test_that("the prepared table holds an attribute on every added column", {
  d <- labelled_source()
  expect_setequal(
    extra_column_attributes(d),
    c("yield:scaled:center", "yield:scaled:scale", "age:label",
      "block:comment", "score:labels", "wet:label", "soil:label",
      "grade:comment", "grade:contrasts", "sown:label")
  )
})

test_that("a redrawn column carries no attribute of the source column", {
  for (md in c("null", "local", "collaborate")) {
    d <- labelled_source()
    s <- clone_of(d, md)
    expect_identical(extra_column_attributes(s), character(), info = md)
    expect_identical(names(s), names(d), info = md)
  }
})

test_that("a kept column carries its values and no attribute beyond them", {
  d <- labelled_source()
  s <- kept_clone(d)
  expect_identical(extra_column_attributes(s), character())
  expect_identical(s$yield, as.vector(d$yield))
  expect_identical(s$age, as.vector(d$age))
  expect_identical(s$score, as.vector(d$score))
  expect_identical(s$wet, as.vector(d$wet))
  expect_identical(s$soil, as.vector(d$soil))
  expect_identical(s$variety, d$variety)
  expect_identical(
    s$block, factor(as.integer(d$block), labels = levels(d$block))
  )
  expect_identical(
    s$grade, factor(as.integer(d$grade), labels = levels(d$grade))
  )
  expect_identical(s$sown, as.Date(as.vector(unclass(d$sown))))
})

test_that("a column keeps its class, levels, time zone and units", {
  d <- clone_source()[seq_len(60L), ]
  d$when <- as.POSIXct("2024-03-01 10:00:00", tz = "UTC") +
    seq_len(60L) * 3600
  d$wait <- as.difftime(seq_len(60L) + 0.5, units = "hours")
  d$grade <- factor(rep(c("lo", "mid", "hi"), 20L),
                    levels = c("lo", "mid", "hi"), ordered = TRUE)
  d$sown <- as.Date("2021-05-01") + seq_len(60L)
  for (md in c("null", "local")) {
    s <- clone_of(d, md)
    expect_s3_class(s$when, "POSIXct")
    expect_identical(attr(s$when, "tzone"), "UTC", info = md)
    expect_s3_class(s$wait, "difftime")
    expect_identical(units(s$wait), "hours", info = md)
    expect_s3_class(s$sown, "Date")
    # The codes of a null clone have no order.
    expect_identical(is.ordered(s$grade), md == "local", info = md)
    expect_identical(nlevels(s$grade), 3L, info = md)
  }
  s <- kept_clone(d)
  rownames(d) <- NULL
  expect_identical(as.data.frame(s), d)
})

test_that("masque(), mask_set() and aliased names give a bare clone too", {
  d <- data.table::as.data.table(labelled_source())
  d[yield == d$yield[1L]]
  data.table::setattr(d, "source_file", "/ward/trial_2024.csv")
  expect_setequal(extra_table_attributes(d), c("index", "source_file"))
  lab <- data.frame(ph = seq_len(20L) + 0.5)
  clones <- list(
    guided = synthetic(quiet_detection(
      masque(d, ask = FALSE, quiet = TRUE, seed = 3L)
    )),
    set = synthetic(quiet_detection(
      mask_set(list(trial = d, lab = lab), seed = 3L, quiet = TRUE)
    ))$trial,
    aliased = synthetic(mask(d, clone_roles(d, "null"), seed = 1L,
                             quiet = TRUE, alias_names = TRUE))
  )
  for (route in names(clones)) {
    s <- clones[[route]]
    expect_identical(extra_table_attributes(s), character(), info = route)
    expect_identical(extra_column_attributes(s), character(), info = route)
  }
})

test_that("masking leaves the caller's table as it was", {
  d <- data.table::as.data.table(clone_source())
  data.table::setkey(d, variety)
  d[yield == d$yield[1L]]
  data.table::setattr(d, "source_file", "/ward/trial_2024.csv")
  data.table::setattr(d$age, "label", "Age at surgery, ward 4")
  before <- as.list(data.table::copy(d))
  s <- clone_of(d, "null")
  expect_identical(as.list(d), before)
  expect_identical(data.table::key(d), "variety")
  expect_identical(names(attributes(attr(d, "index"))), "__yield")
  expect_identical(attr(d, "source_file"), "/ward/trial_2024.csv")
  expect_identical(attr(d$age, "label"), "Age at surgery, ward 4")
})

test_that("a kept column of an S4 class keeps its slots and no more", {
  where <- environment()
  span <- methods::setClass(
    "masqueTestSpan", contains = "numeric", slots = c(hour = "numeric"),
    where = where
  )
  withr::defer(methods::removeClass("masqueTestSpan", where = where))
  x <- span(as.numeric(1:3), hour = c(4, 5, 6))
  labelled <- x
  attr(labelled, "label") <- "Ward 4"
  bare <- masque:::.bare_column(labelled)
  expect_true(isS4(bare))
  expect_identical(bare, x)
  expect_true(methods::validObject(bare))
  expect_identical(attr(labelled, "label"), "Ward 4")
})
