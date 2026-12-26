# Column-name aliasing: the alias_names depth control on mask().

basic <- function(df = iris) {
  r <- propose_roles(df, detect = FALSE, mode = "local")
  set_role(r, "Sepal.Length", role = "outcome")
}

test_that("alias_names = FALSE keeps column names (default)", {
  m <- suppressWarnings(mask(iris, basic(), seed = 1))
  expect_equal(names(synthetic(m)), names(iris))
  expect_null(recipe(m)@column_name_map)
})

test_that("alias_names = TRUE replaces all column names with aliases", {
  m <- suppressWarnings(mask(iris, basic(), seed = 1, alias_names = TRUE))
  expect_equal(
    names(synthetic(m)),
    sprintf("col_%03d", seq_len(ncol(iris)))
  )
  expect_false(any(names(iris) %in% names(synthetic(m))))
})

test_that("alias_names round-trips through apply_recipe + unmask", {
  m <- suppressWarnings(mask(iris, basic(), seed = 1, alias_names = TRUE))
  rec <- recipe(m)
  fwd <- apply_recipe(iris, rec)
  expect_equal(names(fwd), names(synthetic(m)))
  back <- unmask(fwd, rec)
  expect_setequal(names(back), names(iris))
})

test_that("alias_names accepts a character vector for partial aliasing", {
  m <- suppressWarnings(
    mask(iris, basic(), seed = 1, alias_names = c("Species"))
  )
  s <- synthetic(m)
  expect_false("Species" %in% names(s))
  expect_true(all(
    c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width") %in%
      names(s)
  ))
  back <- unmask(apply_recipe(iris, recipe(m)), recipe(m))
  expect_setequal(names(back), names(iris))
})

test_that("alias_names errors on a dropped or unknown column", {
  df <- data.frame(
    id = 1:6, gen = factor(rep(c("a", "b"), 3)), yield = rnorm(6)
  )
  r <- propose_roles(df, mode = "collaborate", detect = FALSE)
  r <- set_role(r, "yield", role = "outcome")
  r <- set_role(r, "id", action = "drop")
  expect_error(
    suppressWarnings(
      mask(df, r, mode = "collaborate", seed = 1, alias_names = c("id"))
    ),
    "not in the synthetic"
  )
  expect_error(
    suppressWarnings(mask(df, r, seed = 1, alias_names = 1L)),
    "must be a single logical"
  )
})

test_that("aliased column names work alongside level aliasing", {
  df <- data.frame(
    gen = factor(rep(c("alpha", "bravo", "charlie"), 4)),
    yield = rnorm(12),
    stringsAsFactors = FALSE
  )
  r <- propose_roles(df, mode = "collaborate", detect = FALSE)
  r <- set_role(r, "yield", role = "outcome")
  r <- set_role(r, "gen", role = "treatment")
  m <- suppressWarnings(
    mask(df, r, mode = "collaborate", seed = 1, alias_names = TRUE)
  )
  s <- synthetic(m)
  # Both the column name and the factor labels are opaque.
  expect_true(all(grepl("^col_", names(s))))
  gen_alias_col <- names(recipe(m)@column_name_map)[
    match("gen", names(recipe(m)@column_name_map))
  ]
  expect_false(any(c("alpha", "bravo", "charlie") %in%
    as.character(s[[unname(unlist(recipe(m)@column_name_map[["gen"]]))]])))
  back <- unmask(apply_recipe(df, recipe(m)), recipe(m))
  expect_equal(as.character(back$gen), as.character(df$gen))
})

test_that("reveal_maps shows the column-name map", {
  m <- suppressWarnings(mask(iris, basic(), seed = 1, alias_names = TRUE))
  out <- capture_full(reveal_maps(recipe(m)))
  expect_match(out, "Sepal.Length")
  expect_match(out, "col_001")
})

# Coded columns of every kind that carries its own name in its codes.
coded_table <- function() {
  data.frame(
    smith_farm = rep(c("north", "south", "east", "west"), each = 12L),
    drug_a = rep(c("p", "q"), 24L), drug_b = rep(c("s", "t", "u"), 16L),
    hiv_status = rep(c("neg", "neg", "pos", "neg", "unk"), length.out = 48L),
    ward_type = rep(c("x", "y", "x", "z"), each = 12L),
    yield = round(5 + sin(1:48), 3), patient = sprintf("P%02d", 1:48)
  )
}

coded_roles <- function(df, mode) {
  r <- propose_roles(df, mode = mode, detect = FALSE)
  r <- set_role(r, "smith_farm", role = "design", action = "alias")
  r <- set_role(r, c("drug_a", "drug_b"), role = "treatment")
  r <- set_role(r, c("hiv_status", "ward_type"), role = "covariate")
  set_role(r, "patient", role = "id", action = "alias")
}

test_that("an aliased column name is not left in the codes of its cells", {
  df <- coded_table()
  for (mode in c("null", "collaborate")) {
    r <- coded_roles(df, mode)
    m <- suppressWarnings(mask(df, r, mode = mode, seed = 1L, alias_names = TRUE))
    s <- synthetic(m)
    text <- c(names(s), unlist(lapply(s, function(x) {
      c(as.character(x), levels(x))
    })))
    for (nm in names(df)) {
      expect_false(any(grepl(nm, text, fixed = TRUE)), label = paste(mode, nm))
    }
    expect_match(as.character(s$col_001), "^col_001_D[0-9]{3}$")
    # The recipe still maps both ways.
    fwd <- apply_recipe(df, recipe(m))
    expect_identical(as.character(fwd$col_001), as.character(s$col_001))
    back <- unmask(fwd, recipe(m))
    for (nm in setdiff(names(df), "yield")) {
      expect_identical(as.character(back[[nm]]), df[[nm]], label = nm)
    }
    # The draws are those of a clone with its real names.
    plain <- synthetic(suppressWarnings(mask(df, r, mode = mode, seed = 1L)))
    expect_identical(s$col_006, plain$yield)
    expect_identical(sub("^col_004", "hiv_status", as.character(s$col_004)),
                     as.character(plain$hiv_status))
  }
})

test_that("only the names that are aliased leave the codes", {
  df <- coded_table()
  m <- suppressWarnings(mask(
    df, coded_roles(df, "null"), seed = 1L, alias_names = "hiv_status"
  ))
  s <- synthetic(m)
  expect_match(as.character(s$col_004), "^col_004_L")
  expect_match(as.character(s$smith_farm), "^smith_farm_D")
})
