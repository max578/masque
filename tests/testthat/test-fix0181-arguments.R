# Each argument a wrapper forwards is passed once, on a table it changes. The
# reference is a direct mask() call with the same argument and seed.

quiet_masque <- function(expr) suppressMessages(suppressWarnings(expr))

# One row per rate x variety x block, a trailing blank in one label, a rate
# effect far above the noise.
arg_table <- function() {
  d <- expand.grid(
    rate = c("N0", "N60", "N120"), variety = c("V1", "V2"),
    block = sprintf("B%02d", 1:12), KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )
  d$yield <- c(N0 = 5, N60 = 25, N120 = 45)[d$rate] +
    withr::with_seed(1L, stats::rnorm(nrow(d)))
  d$variety[1L] <- "V1 "
  d
}

arg_roles <- function(df, mode) {
  r <- quiet_masque(propose_roles(df, mode = mode, detect = FALSE))
  r <- set_role(r, "rate", role = "treatment")
  r <- set_role(r, c("variety", "block"), role = "design")
  set_role(r, "yield", role = "outcome")
}

arg_cases <- list(
  conditional = list(mode = "local", args = list(conditional = TRUE)),
  ladder = list(
    mode = "local", args = list(conditional = TRUE, ladder = "levels"),
    without = list(conditional = TRUE)
  ),
  clean = list(mode = "local", args = list(clean = "off")),
  alias_names = list(mode = "local", args = list(alias_names = TRUE)),
  noise = list(mode = "null", args = list(noise = "standard"))
)

direct <- function(df, case, args, seed) {
  quiet_masque(synthetic(do.call(mask, c(
    list(df, arg_roles(df, case$mode), mode = case$mode, seed = seed), args
  ))))
}

test_that("mask_set() forwards each argument to every table", {
  tables <- list(a = arg_table(), b = arg_table()[1:36, ])
  for (nm in names(arg_cases)) {
    case <- arg_cases[[nm]]
    m <- quiet_masque(do.call(mask_set, c(list(
      tables, roles = lapply(tables, arg_roles, mode = case$mode),
      links = FALSE, mode = case$mode, seed = 1L, quiet = TRUE
    ), case$args)))
    for (tab in names(tables)) {
      seed <- recipe(m)@recipes[[tab]]@seed
      with_arg <- direct(tables[[tab]], case, case$args, seed)
      without <- direct(tables[[tab]], case, case$without, seed)
      expect_false(isTRUE(all.equal(with_arg, without)), info = paste(nm, tab))
      expect_equal(synthetic(m)[[tab]], with_arg, info = paste(nm, tab))
    }
  }
})

test_that("masque() forwards each argument for one table and for a set", {
  df <- arg_table()
  for (nm in names(arg_cases)) {
    case <- arg_cases[[nm]]
    roles <- arg_roles(df, case$mode)
    common <- list(mode = case$mode, seed = 1L, ask = FALSE, quiet = TRUE)
    one <- quiet_masque(do.call(
      masque, c(list(df, roles = roles), common, case$args)
    ))
    expect_equal(synthetic(one), direct(df, case, case$args, 1L), info = nm)

    if (identical(nm, "noise")) next
    set <- quiet_masque(do.call(masque, c(
      list(list(a = df), roles = list(a = roles)), common, case$args
    )))
    seed <- recipe(set)@recipes$a@seed
    expect_equal(
      synthetic(set)$a, direct(df, case, case$args, seed), info = nm
    )
  }
})

test_that("a set masked with alias_names = TRUE still joins on its key", {
  tables <- list(
    plots = data.frame(site = rep(sprintf("S%02d", 1:15), 4L),
                       yield = seq_len(60L) + 0.5),
    sites = data.frame(site = sprintf("S%02d", 1:15), rain = 1:15 * 30 + 0.5)
  )
  roles <- lapply(tables, function(d) {
    r <- quiet_masque(propose_roles(d, mode = "collaborate", detect = FALSE))
    set_role(r, "site", role = "design", action = "alias")
  })
  m <- quiet_masque(mask_set(
    tables, roles, mode = "collaborate", seed = 1L, alias_names = TRUE,
    quiet = TRUE
  ))
  s <- synthetic(m)
  expect_true("site" %in% names(s$plots) && "site" %in% names(s$sites))
  expect_false(any(c("yield", "rain") %in% unlist(lapply(s, names))))
  expect_identical(nrow(merge(s$plots, s$sites, by = "site")), 60L)
})

test_that("masque(overwrite = ) guards an existing file", {
  df <- arg_table()
  out <- withr::local_tempfile(fileext = ".csv", lines = "kept")
  run <- function(...) {
    quiet_masque(masque(
      df, roles = arg_roles(df, "local"), mode = "local", seed = 1L,
      out = out, ask = FALSE, quiet = TRUE, ...
    ))
  }
  expect_error(run(), "already exists")
  expect_identical(readLines(out), "kept")
  m <- run(overwrite = TRUE)
  expect_equal(data.table::fread(out)$yield, synthetic(m)$yield)
})

test_that("write_set(allow_high = TRUE) writes, warns and leaves the recipe", {
  df <- withr::with_seed(6L, data.frame(b = rep(1:4, 10L), y = stats::rnorm(40L)))
  r <- propose_roles(df, detect = FALSE, mode = "collaborate")
  r <- set_role(r, "y", role = "outcome", action = "keep")
  m <- quiet_masque(mask_set(
    list(t1 = df), list(t1 = r), mode = "collaborate", seed = 1L,
    allow_kept_outcome = TRUE, quiet = TRUE
  ))
  dir <- file.path(withr::local_tempdir(), "set")
  expect_error(write_set(m, dir), class = "masque_blocked_write")
  expect_false(dir.exists(dir))
  expect_warning(
    write_set(m, dir, allow_high = TRUE), class = "masque_high_override"
  )
  expect_identical(list.files(dir), "t1.csv")
})

test_that("handover(name = ) and data_card(spatial = ) reach the card", {
  skip_if_not_installed("yaml")
  df <- .card_plots()
  df$row <- rep(1:12, 6L)
  df$column <- rep(1:6, each = 12L)
  r <- .card_roles(df)
  r <- set_role(r, c("row", "column"), role = "design", action = "keep")
  m <- quiet_masque(mask(df, r, seed = 1L))
  card <- data_card(m, spatial = c("row", "column"))
  expect_identical(card$design$spatial_cols, c("row", "column"))
  expect_null(data_card(m)$design$spatial_cols)

  dir <- file.path(withr::local_tempdir(), "out")
  quiet_masque(handover(m, dir, name = "trial_7", allow_high = TRUE))
  card <- yaml::read_yaml(file.path(dir, "card.yaml"))
  expect_identical(card$table$name, "trial_7")
})

test_that("conform_table(max_levels = , clean = ) set what is reported", {
  df <- data.frame(
    code = rep(sprintf("c%02d", 1:8), 5L), stringsAsFactors = FALSE
  )
  df$code[1L] <- "c01 "
  type_of <- function(...) {
    ct <- conform_table(df, types = "auto", quiet = TRUE, ...)
    class(ct$data$code)
  }
  expect_identical(type_of(), "factor")
  expect_identical(type_of(max_levels = 7L), "character")
  labels <- function(clean) {
    ct <- conform_table(
      df, merge_labels = "off", types = "off", clean = clean, quiet = TRUE
    )
    unique(ct$data$code)
  }
  expect_length(labels("auto"), 8L)
  expect_length(labels("off"), 9L)
})

test_that("masque_plan(events = , ladder = ) masks as the arguments do", {
  ev <- .events_fixture(200L)
  r <- quiet_masque(.events_roles(ev))
  a <- quiet_masque(mask(ev, masque_plan(r, events = .events_spec), seed = 1L))
  b <- quiet_masque(mask(ev, r, mode = "local", events = .events_spec, seed = 1L))
  plain <- quiet_masque(mask(ev, r, mode = "local", seed = 1L))
  expect_equal(synthetic(a), synthetic(b))
  expect_false(isTRUE(all.equal(synthetic(a), synthetic(plain))))

  df <- arg_table()
  case <- arg_cases$ladder
  plan <- masque_plan(
    arg_roles(df, "local"), conditional = TRUE, ladder = "levels"
  )
  expect_equal(
    quiet_masque(synthetic(mask(df, plan, seed = 1L))),
    direct(df, case, case$args, 1L)
  )
})

test_that("read_set(pattern = , sheets = ) read what they name", {
  dir <- withr::local_tempdir()
  utils::write.csv(iris, file.path(dir, "trial_a.csv"), row.names = FALSE)
  utils::write.csv(mtcars, file.path(dir, "other.csv"), row.names = FALSE)
  expect_named(read_set(dir, pattern = "^trial_"), "trial_a")

  skip_if_not_installed("writexl")
  skip_if_not_installed("readxl")
  book <- file.path(dir, "book.xlsx")
  writexl::write_xlsx(list(first = iris, second = mtcars), book)
  expect_named(read_set(book, sheets = "second"), "second")
})
