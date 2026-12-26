# In null and collaborate mode a role found by detection alone is listed and
# warned about, not applied. Local mode applies it as before.

# Six clinics of 40 patients: `sex` is measured, and crossed with `site`.
clinic_table <- function() {
  i <- seq_len(240L)
  data.frame(
    site = factor(rep(sprintf("C%d", 1:6), each = 40L)),
    age = round(60 + 12 * sin(i * 1.3)),
    sex = rep(c("F", "M"), 120L),
    marker = round(exp(sin(i * 0.7)), 2),
    stringsAsFactors = FALSE
  )
}

# Twenty animals in four equal groups, weighed on six days. `dose` names the
# numeric column that is constant within a group.
group_table <- function(dose = "dose_mg", values = c(0, 5, 10, 20)) {
  d <- expand.grid(day = 1:6, animal = sprintf("A%02d", 1:20),
                   stringsAsFactors = FALSE)
  group <- rep(1:4, each = 5L)[as.integer(sub("A", "", d$animal))]
  d[[dose]] <- values[group]
  d$weight <- round(300 + 25 * sin(seq_len(nrow(d)) * 1.1), 1)
  d
}

# A split-plot trial with one-letter names, so no column has a role by name.
oats_table <- function() {
  d <- expand.grid(
    N = c("0.0cwt", "0.2cwt", "0.4cwt", "0.6cwt"),
    V = c("Golden", "Marvel", "Victory"),
    B = sprintf("B%d", 1:6),
    stringsAsFactors = FALSE
  )
  d$Y <- round(100 + 20 * sin(seq_len(nrow(d)) * 0.9))
  d
}

# The proposal for `d` in `mode`, with each not-applied warning caught.
proposal <- function(d, mode, ...) {
  seen <- list()
  r <- withCallingHandlers(
    propose_roles(d, mode = mode, ...),
    masque_detected_role_not_applied = function(w) {
      seen[[length(seen) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  list(roles = r, warnings = seen)
}

role_of <- function(r, col) {
  r <- as.data.frame(r)
  paste(r$role[r$col == col], r$action[r$col == col], sep = "/")
}

# The clone of `d` under `roles`, with the small-sample warning muffled.
clone_under <- function(d, roles, mode) {
  m <- suppressWarnings(
    mask(d, roles, mode = mode, seed = 1L, quiet = TRUE),
    classes = "masque_noise_small_sample"
  )
  as.data.frame(synthetic(m))
}

# TRUE when two label vectors pair off one to one over the rows.
one_to_one <- function(a, b) {
  t <- table(as.character(a), as.character(b))
  all(rowSums(t > 0L) == 1L) && all(colSums(t > 0L) == 1L)
}

test_that("local mode applies a detected role, as before", {
  clinic <- proposal(clinic_table(), "local")
  expect_identical(role_of(clinic$roles, "sex"), "treatment/keep")
  expect_length(clinic$warnings, 0L)
  group <- proposal(group_table(), "local")
  expect_identical(role_of(group$roles, "dose_mg"), "design/keep")
  expect_length(group$warnings, 0L)
  expect_length(proposal(oats_table(), "local")$warnings, 0L)
})

test_that("a measured column beside `site` is not made the treatment", {
  d <- clinic_table()
  for (md in c("null", "collaborate")) {
    res <- proposal(d, md)
    expect_match(role_of(res$roles, "sex"), "^covariate/", info = md)
    expect_match(role_of(res$roles, "site"), "^design/", info = md)
    s <- clone_under(d, res$roles, md)
    expect_false(one_to_one(d$sex, s$sex), info = md)
    expect_true(one_to_one(d$site, s$site), info = md)
  }
})

test_that("a numeric column in equal groups is not kept as design", {
  for (md in c("null", "collaborate")) {
    for (col in c("dose_mg", "age_years")) {
      values <- if (col == "dose_mg") c(0, 5, 10, 20) else c(34, 41, 58, 63)
      d <- group_table(col, values)
      res <- proposal(d, md)
      where <- paste(md, col)
      expect_match(role_of(res$roles, col), "^covariate/", info = where)
      expect_false(grepl("keep$", role_of(res$roles, col)), info = where)
      s <- clone_under(d, res$roles, md)
      expect_false(identical(as.numeric(s[[col]]), d[[col]]), info = where)
    }
  }
})

test_that("the warning names each column and the call that applies its role", {
  for (md in c("null", "collaborate")) {
    clinic <- proposal(clinic_table(), md)
    expect_length(clinic$warnings, 1L)
    w <- clinic$warnings[[1L]]
    expect_identical(w$cols, "sex")
    expect_identical(w$suggested, "treatment")
    expect_identical(w$calls, "set_role(roles, \"sex\", role = \"treatment\")")
    text <- gsub("[[:space:]]+", " ", conditionMessage(w))
    expect_match(text, "sex", fixed = TRUE)
    expect_match(text, "set_role(roles, \"sex\", role = \"treatment\")",
                 fixed = TRUE)

    group <- proposal(group_table(), md)
    expect_length(group$warnings, 1L)
    w <- group$warnings[[1L]]
    expect_true("dose_mg" %in% w$cols, info = md)
    expect_identical(w$suggested[w$cols == "dose_mg"], "design")
  }
})

test_that("a detected treatment the rules held back is named too", {
  d <- oats_table()
  for (md in c("null", "collaborate")) {
    res <- proposal(d, md)
    expect_length(res$warnings, 1L)
    w <- res$warnings[[1L]]
    expect_setequal(w$cols, c("N", "V"))
    expect_identical(unique(w$suggested), "treatment")
    expect_match(role_of(res$roles, "V"), "^covariate/", info = md)
  }
})

test_that("the proposal lists the role that was not applied", {
  res <- proposal(clinic_table(), "null")
  notes <- as.data.frame(res$roles)
  expect_match(notes$notes[notes$col == "sex"],
               "detect_design suggests treatment, not applied in null mode",
               fixed = TRUE)
})

test_that("the suggested call applies the role", {
  d <- clinic_table()
  res <- proposal(d, "null")
  r <- eval(parse(text = res$warnings[[1L]]$calls),
            list(roles = res$roles, set_role = set_role))
  expect_identical(role_of(r, "sex"), "treatment/alias")
  s <- clone_under(d, r, "null")
  expect_true(one_to_one(d$sex, s$sex))
})

test_that("a role given by the column name is applied and not warned about", {
  d <- clinic_table()
  names(d)[names(d) == "sex"] <- "treatment"
  for (md in c("null", "collaborate")) {
    res <- proposal(d, md)
    expect_match(role_of(res$roles, "treatment"), "^treatment/", info = md)
    expect_length(res$warnings, 0L)
  }
})

test_that("detect = FALSE and the guided call behave alike", {
  d <- clinic_table()
  expect_length(proposal(d, "null", detect = FALSE)$warnings, 0L)
  expect_warning(
    m <- masque(d, ask = FALSE, quiet = TRUE, seed = 1L),
    class = "masque_detected_role_not_applied"
  )
  expect_false(one_to_one(d$sex, synthetic(m)$sex))
})

test_that("the printed call runs as pasted, whatever the column name", {
  odd <- c(
    "applied nitrogen rate kg N per ha at sowing in the early season",
    "5\" line", "a\\b", "gen\nx", "`x`", "g{a}", "it's"
  )
  withr::local_options(cli.width = 60L, width = 60L)
  for (nm in odd) {
    d <- expand.grid(rep = 1:4, g = paste0("L", 1:10), stringsAsFactors = FALSE)
    d$yield <- withr::with_seed(8, stats::rnorm(40L))
    names(d)[2L] <- nm
    res <- proposal(d, "null")
    expect_length(res$warnings, 1L)
    lines <- strsplit(cli::ansi_strip(conditionMessage(res$warnings[[1L]])), "\n")[[1L]]
    call <- trimws(grep("set_role(", lines, fixed = TRUE, value = TRUE))
    expect_length(call, 1L)
    r <- eval(parse(text = call), list(roles = res$roles, set_role = set_role))
    expect_identical(r$role[r$col == nm], "treatment", label = encodeString(nm))
  }
})

# Three tables with a line column that only detection reads as a treatment.
line_set <- function(name = "gen") {
  tabs <- lapply(stats::setNames(1:3, c("agronomy", "lab \"2\"", "q{1}")), function(k) {
    d <- expand.grid(rep = 1:4, g = paste0("L", 1:10), stringsAsFactors = FALSE)
    d$y <- withr::with_seed(8 + k, stats::rnorm(40L))
    names(d)[2:3] <- c(name, paste0("y", k))
    d
  })
  c(tabs, list(plain = data.frame(z = tabs[[1L]]$y1)))
}

# The value of `expr`, and its not-applied warnings.
caught <- function(expr) {
  seen <- list()
  value <- withCallingHandlers(
    # Unconfirmed, the column joins no tables, which has a warning of its own.
    suppressWarnings(
      expr, classes = c("masque_name_repaired", "masque_table_not_linked")
    ),
    masque_detected_role_not_applied = function(w) {
      seen[[length(seen) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  list(value = value, warnings = seen)
}

test_that("a set gives one warning, whose calls run as pasted", {
  withr::local_options(cli.width = 60L, width = 60L)
  for (nm in c("gen", "gen line", "g\"{a}")) {
    input <- line_set(nm)
    for (md in c("null", "collaborate")) {
      runs <- list(
        mask_set = caught(mask_set(input, mode = md, seed = 1L, quiet = TRUE)),
        masque = caught(masque(input, mode = md, ask = FALSE, seed = 1L,
                               quiet = TRUE))
      )
      for (fn in names(runs)) {
        where <- paste(fn, md, encodeString(nm))
        expect_length(runs[[fn]]$warnings, 1L)
        w <- runs[[fn]]$warnings[[1L]]
        expect_identical(w$tables, names(input)[1:3], label = where)
        expect_identical(w$cols, rep(nm, 3L), label = where)
        # Paste the indented lines of the printed text, as a reader would.
        lines <- strsplit(cli::ansi_strip(conditionMessage(w)), "\n")[[1L]]
        at <- grep("^  roles", lines)
        expect_length(at, 4L)
        env <- list2env(list(input = input))
        quiet_detection(eval(parse(text = lines[at]), env))
        for (tab in names(input)[1:3]) {
          r <- env$roles[[tab]]
          expect_identical(r$role[r$col == nm], "treatment", label = where)
        }
        again <- caught(mask_set(input, roles = env$roles, seed = 1L, quiet = TRUE))
        expect_length(again$warnings, 0L)
        expect_length(recipe(again$value)@links, 1L)
      }
    }
  }
})

test_that("a role applied by detection in local mode is confirmed elsewhere", {
  for (d in list(clinic_table(), group_table())) {
    col <- intersect(c("sex", "dose_mg"), names(d))
    local <- proposal(d, "local")$roles
    for (md in c("null", "collaborate")) {
      direct <- proposal(d, md)
      res <- caught(suppressMessages(roles_validate(local, d, mode = md)))
      where <- paste(col, md)
      expect_length(res$warnings, 1L)
      expect_true(col %in% res$warnings[[1L]]$cols, label = where)
      got <- as.data.frame(res$value)
      want <- as.data.frame(direct$roles)
      expect_identical(got[c("col", "role", "action")],
                       want[c("col", "role", "action")], label = where)
      m <- caught(suppressMessages(suppressWarnings(
        mask(d, local, mode = md, seed = 1L, quiet = TRUE),
        classes = "masque_noise_small_sample"
      )))
      expect_length(m$warnings, 1L)
      expect_false(one_to_one(d[[col]], synthetic(m$value)[[col]]), label = where)
    }
  }
})

test_that("a detected role the owner has set is not taken back", {
  d <- clinic_table()
  local <- proposal(d, "local")$roles
  set <- set_role(local, "sex", role = "treatment")
  pinned <- set_role(local, "sex", action = "alias")
  edited <- local
  edited$role[edited$col == "sex"] <- "outcome"
  for (md in c("null", "collaborate")) {
    for (r in list(set, pinned)) {
      res <- caught(suppressMessages(roles_validate(r, d, mode = md)))
      expect_length(res$warnings, 0L)
      expect_identical(role_of(res$value, "sex"), "treatment/alias", label = md)
    }
  }
  res <- caught(suppressMessages(roles_validate(edited, d, mode = "null")))
  expect_match(role_of(res$value, "sex"), "^outcome/")
})

test_that("a role held back in null mode stays held back in local mode", {
  d <- clinic_table()
  null <- proposal(d, "null")$roles
  res <- caught(suppressMessages(suppressWarnings(
    roles_validate(null, d, mode = "local"), classes = "masque_mode_downgrade"
  )))
  expect_length(res$warnings, 0L)
  expect_match(role_of(res$value, "sex"), "^covariate/")
})

test_that("a detected environment is coded, whatever mode proposed it", {
  d <- expand.grid(
    gen = sprintf("G%02d", 1:8), rep = 1:3,
    env = c("Roseworthy", "Minnipa", "Loxton"), stringsAsFactors = FALSE
  )
  d$yield <- round(4 + sin(seq_len(nrow(d)) * 1.3), 2)
  want <- role_of(proposal(d, "collaborate")$roles, "env")
  expect_identical(want, "design/alias")
  for (from in c("null", "local")) {
    r <- proposal(d, from)$roles
    res <- caught(suppressMessages(roles_validate(r, d, mode = "collaborate")))
    expect_identical(role_of(res$value, "env"), want, label = from)
  }
})

test_that("a numeric environment from local roles is warned about", {
  d <- expand.grid(
    gen = sprintf("G%02d", 1:8), rep = 1:3, year = 2019:2021,
    stringsAsFactors = FALSE
  )
  d$yield <- round(4 + sin(seq_len(nrow(d)) * 1.3), 2)
  expect_warning(
    quiet_detection(propose_roles(d, mode = "collaborate")),
    class = "masque_environment_disclosure"
  )
  r <- proposal(d, "local")$roles
  expect_warning(
    caught(suppressMessages(roles_validate(r, d, mode = "collaborate"))),
    class = "masque_environment_disclosure"
  )
})

test_that("a set given local roles names each table, by the owner's names", {
  for (nm in c("gen", "gen line")) {
    input <- line_set(nm)
    roles <- caught(lapply(input, propose_roles, mode = "local"))$value
    res <- caught(suppressMessages(
      mask_set(input, roles = roles, mode = "null", seed = 1L, quiet = TRUE)
    ))
    expect_length(res$warnings, 1L)
    w <- res$warnings[[1L]]
    expect_identical(w$tables, names(input)[1:3])
    expect_identical(w$cols, rep(nm, 3L))
    lines <- strsplit(cli::ansi_strip(conditionMessage(w)), "\n")[[1L]]
    at <- grep("^  roles", lines)
    expect_length(at, 3L)
    env <- list2env(list(roles = roles))
    eval(parse(text = lines[at]), env)
    again <- caught(suppressMessages(
      mask_set(input, roles = env$roles, mode = "null", seed = 1L, quiet = TRUE)
    ))
    expect_length(again$warnings, 0L)
    expect_length(recipe(again$value)@links, 1L)

    # One table: the call names the column as the owner's roles table does.
    one <- caught(suppressMessages(
      mask(input[[1L]], roles[[1L]], mode = "null", seed = 1L, quiet = TRUE)
    ))
    expect_length(one$warnings, 1L)
    expect_identical(one$warnings[[1L]]$cols, nm)
  }
})
