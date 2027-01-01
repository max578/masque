#' Mask a multi-table set with cross-table-consistent aliasing
#'
#' The set-level counterpart to [mask()]. Takes a folder of tabular
#' files, an Excel workbook, or a named list of data frames and produces
#' one synthetic table per input table plus a single private recipe
#' bundle. Columns that are shared across tables - a site code, a
#' genotype name, a plot id appearing in several tables - are aliased
#' *identically everywhere they occur*, so a join written against the
#' synthetic set still resolves on the masked data.
#'
#' @section Links:
#'
#' A *link* is a column name that appears in two or more tables with a
#' compatible kind and overlapping values - the join keys of the set.
#' `mask_set()` proposes links automatically and prints them; pass
#' `links` to override. Linked columns are aliased in place with a shared
#' map (built over the union of values across all tables), so identical
#' original values map to identical aliases in every table. The aliases
#' read `<col>_K001`, `<col>_K002`, ..., assigned at random and, when `seed`
#' is set, the same for the same seed. Set a linked column's action to
#' `keep` in its roles table to pass it through unmasked instead.
#'
#' A numeric outcome or covariate that is simulated is not a link, even when
#' two tables hold the same values, as rounded yields do. Name a numeric key in
#' `links`, or give it the action `alias` or `keep`, to join on it.
#'
#' In null and collaborate mode a categorical covariate is not a link either,
#' because one code per value would keep its pattern over the rows. To join on
#' it, give it the role `treatment` or `design` if that is what it is, or name
#' it in `links`. A column named there is coded, not simulated: the clone shows
#' which of its rows share a value, and a yes/no outcome can be read from its two
#' codes. Name keys only. In those modes [audit_mask()] grades a covariate or
#' outcome named there `medium`, and a covariate `high` in a table where a single
#' row holds one of its values, as in a lookup table with one row per key. The
#' order of the rows of such a table can give the codes back.
#' [write_set()] refuses a set with a `high` column unless `allow_high = TRUE`.
#'
#' One `masque_table_not_linked` warning lists the shared columns that some
#' tables are not linked on, and why: the values match no linked table, the type
#' differs, or the column is simulated or dropped there. When every table
#' simulates the column, it is listed if it holds labels, or whole numbers that
#' are unique in one table and pair with another table, as a lookup key does. A
#' numeric key that repeats in every table is not listed, and neither is a column
#' drawn as noise in every table, the default in null mode.
#'
#' @section Coordinates:
#'
#' `mask_set()` has no `coords` argument, and it stops when a column named as a
#' coordinate would be kept. Drop such columns, as [propose_roles()] proposes.
#' [mask()] can coarsen the positions of one table on its own.
#'
#' @param input A folder path, an `.xlsx` / `.xls` path, or a named list
#'   of data frames - anything [read_set()] accepts. A list element may also
#'   be a [conform_table()] result: its cleaning record and conform
#'   decisions are used for that table and recorded on its recipe.
#' @param roles Optional named list of roles tables, one per input table
#'   (names must match). When `NULL` (default), [propose_roles()] runs on
#'   each table for the chosen `mode`. Supply edited tables for full
#'   control.
#' @param links Optional override for link detection: a character vector
#'   of column names to treat as cross-table links, or `FALSE` to disable
#'   linking entirely (each table masked independently). When `NULL`
#'   (default), links are detected automatically. A character vector
#'   replaces the automatic links, so a key must be named too, and a noise
#'   column named there is aliased from its real values instead of drawn. A
#'   shared column is left out of the automatic links, and dropped, when you
#'   give it the action `drop` or its name suggests personal data. An
#'   identifier or text key that is only dropped by default is linked and
#'   coded, so that the tables still join, unless every other table simulates
#'   it: it then leaves the clone, and a warning says so. A column named here
#'   stays, as a coded key, also in a table whose roles drop it, with a
#'   `masque_link_overrides_drop` warning. To keep it out of a table, remove it
#'   from that table first. A
#'   named column that no two tables can be linked on, because the types differ
#'   or no value is shared, stops the call with `masque_bad_links_refusal`. A
#'   table left out of a link that the others have is named in a
#'   `masque_table_not_linked` warning.
#' @param mode One of `"null"`, `"local"` or `"collaborate"`. When omitted
#'   and `roles` are supplied, inherit their common mode. Tables prepared for
#'   different modes must be reconciled explicitly. Otherwise default to
#'   `"null"`. In null and collaborate mode a categorical covariate is not
#'   linked across tables unless it is named in `links`, and in every mode the
#'   same holds for a simulated number. See the section on links for the
#'   warnings.
#' @param seed `NULL` (default), an integer, or the key of an earlier bundle; see
#'   [mask()]. Each table draws from a stream of its own derived from it.
#' @param clean Hygiene mode passed to [clean_table()] for every table
#'   (`"auto"`, `"report"`, or `"off"`).
#' @param alias_names Hide column names. `FALSE` (default) keeps them;
#'   `TRUE` aliases every non-link column (linked join keys keep their
#'   names so the synthetic set stays joinable). A character vector names the
#'   columns to alias, in whichever tables have them. Dropped columns are passed
#'   over. A name that no table has
#'   stops the call with `masque_bad_alias_names_refusal`. A linked key named
#'   there keeps its name, with a `masque_alias_names_linked` warning.
#' @param conditional `FALSE` (default), `TRUE` or `"design"`. Passed through to
#'   each per-table [mask()] call: when `TRUE`, every table's numeric
#'   block is re-simulated within its own treatment-by-design strata so
#'   the treatment-to-outcome relationship survives the clone. See
#'   [mask()] for the full account.
#' @param ladder Drop order of the conditioning ladder, `"hierarchy"` (default)
#'   or `"levels"`; passed through to each [mask()] call.
#' @param grain Single logical (default `TRUE`); passed through to each
#'   [mask()] call, which synthesises a unit-constant column once per unit.
#' @param allow_kept_outcome Single logical, passed to each [mask()] call:
#'   `TRUE` allows a kept outcome in a null or collaborate clone and records
#'   it.
#' @param noise The draw behind the `noise` action, `"summary"` (default) or
#'   `"standard"`; passed to each [mask()] call.
#' @param quiet Logical; suppress the link / hygiene report, including the
#'   hint that a table looks like documentation. Warnings, including the one
#'   for a table left out of a link, are still raised.
#' @param sheets For an Excel workbook, the sheets to read (default: all);
#'   passed to [read_set()].
#' @param info Optional character vector of table names (sheet names, or
#'   file names without extension) to set aside as documentation, for
#'   example a data dictionary. They are set aside before masking: not
#'   masked, not in the synthetic set, not written by [write_set()], and
#'   their content is not kept. Their names are
#'   recorded on the recipe bundle. A table that looks like documentation
#'   and is not named here raises a hint (a message of class
#'   `masque_info_hint`); the hint decides nothing.
#' @param ... Must be empty: any argument here is refused with
#'   `masque_unused_arg_refusal`.
#'
#' @return A `masque_set` S7 object. Use [synthetic()] for the named list
#'   of synthetic tables and [recipe()] for the private recipe bundle.
#'
#' @examples
#' tables <- list(
#'   plots = data.frame(
#'     site = rep(c("A", "B", "C", "D", "E"), each = 2),
#'     gen = rep(c("x", "y"), 5),
#'     yield = c(3.1, 2.9, 4.0, 3.7, 3.3, 3.5, 2.8, 3.0, 3.9, 3.6)
#'   ),
#'   sites = data.frame(
#'     site = c("A", "B", "C", "D", "E"),
#'     rainfall = c(420, 560, 390, 610, 480)
#'   )
#' )
#' roles <- lapply(tables, propose_roles, mode = "collaborate", detect = FALSE)
#' roles <- lapply(roles, set_role, "site", action = "alias")
#' m <- mask_set(tables, roles = roles, seed = 1, quiet = TRUE)
#' synthetic(m)$plots$site
#' synthetic(m)$sites$site # same aliases -> the join still works
#'
#' @seealso [mask()], [read_set()], [write_set()], [audit_mask()],
#'   [data_card()], [reveal_maps()].
#' @export
mask_set <- function(input,
                     roles = NULL,
                     links = NULL,
                     mode = c("null", "local", "collaborate"),
                     seed = NULL,
                     clean = c("auto", "report", "off"),
                     alias_names = FALSE,
                     conditional = FALSE,
                     ladder = c("hierarchy", "levels"),
                     grain = TRUE,
                     allow_kept_outcome = FALSE,
                     noise = c("summary", "standard"),
                     quiet = FALSE,
                     sheets = NULL,
                     info = NULL,
                     ...) {
  .refuse_unused_dots("mask_set", ...)
  withr::local_preserve_seed()
  ladder <- match.arg(ladder)
  if (is.list(roles) && any(vapply(roles, S7::S7_inherits, logical(1L), .plan_class))) {
    .plan_refuse(
      c(
        "{.fn mask_set} does not take a plan.",
        i = paste0(
          "Give it the roles table of each plan, {.code plan@roles}, and pass ",
          "the other settings of the plan as arguments."
        ),
        i = paste0(
          "{.code mask(df, plan)} on each table also runs, but each table then ",
          "gets codes of its own and the tables no longer join."
        )
      ),
      "unsupported"
    )
  }
  # Check the shape of `roles` before reading its mode, so a wrong argument
  # is reported as such.
  if (!is.null(roles)) .check_roles_shape(roles)
  if (missing(mode)) {
    mode <- "null"
    if (!is.null(roles) && is.list(roles)) {
      role_modes <- unique(vapply(roles, function(role_table) {
        attr(role_table, "mode") %||% NA_character_
      }, character(1L)))
      role_modes <- stats::na.omit(role_modes)
      if (length(role_modes) > 1L) {
        cli::cli_abort(c(
          "Supplied `roles` were prepared for multiple modes.",
          "i" = "Set `mode` explicitly after reconciling the role tables."
        ), class = c("masque_mode_conflict_refusal", "orchestra_refusal"))
      }
      if (length(role_modes) == 1L) {
        mode <- role_modes[[1L]]
      } else {
        cli::cli_warn(c(
          paste0(
            "No {.arg mode} was supplied and no supplied {.arg roles} table ",
            "carries mode provenance."
          ),
          "i" = paste0(
            "Defaulting to {.val null}. Pass {.code mode =} explicitly, ",
            "or keep the tables from {.fn propose_roles} (a ",
            "{.fn data.table} copy or a CSV round-trip strips the mode ",
            "attribute)."
          )
        ), class = "masque_mode_unset")
      }
    }
  }
  mode <- match.arg(mode, .modes())
  noise <- .check_noise_arg(noise)
  clean <- match.arg(clean)

  # A table given as a conform_table() result was cleaned and conformed
  # already; its own record is used and its decisions go on its recipe.
  split <- .split_conformance(input)
  tables <- read_set(split$input, sheets = sheets)

  # Documentation tables are set aside before anything reads their content;
  # only their names are kept.
  info <- .check_info(info, names(tables))
  tables <- tables[setdiff(names(tables), info)]
  conformed <- split$conformed[setdiff(names(split$conformed), info)]
  table_names <- names(tables)
  if (!quiet) {
    if (length(info)) {
      cli::cli_alert_info("Set aside, not masked: {.val {info}}.")
    }
    .hint_info(tables)
  }

  # Hygiene per table (names legalised, whitespace trimmed) up front, so
  # link detection and roles see the cleaned schema. Each table's record goes
  # to its recipe so the set round-trips like a single table.
  cleaning <- stats::setNames(vector("list", length(tables)), table_names)
  for (nm in table_names) {
    if (nm %in% names(conformed)) {
      cleaning[[nm]] <- .cleaning_record(conformed[[nm]]$cleaning)
    } else {
      cl <- clean_table(tables[[nm]], clean = clean, quiet = TRUE)
      tables[[nm]] <- cl$data
      cleaning[[nm]] <- .cleaning_record(cl)
    }
  }

  # Roles: proposed per table unless supplied. Supplied roles may name the
  # original headers or the cleaned ones.
  if (is.null(roles)) {
    roles <- .propose_set_roles(tables, lapply(cleaning, `[[`, "name_map"), mode)
  } else {
    .check_roles_list(roles, tables)
    aligned <- lapply(stats::setNames(nm = table_names), function(nm) {
      .align_roles_cols(
        roles[[nm]], cleaning[[nm]]$name_map, names(tables[[nm]])
      )
    })
    # Links follow the actions, so these are settled for `mode` first.
    roles <- .validate_set_roles(roles, aligned, tables, mode)
  }

  # Link detection -> shared alias maps. `.build_shared_maps()` fills each
  # group's `$map` and indexes the maps by table for the mask() calls.
  resolved <- .resolve_links(tables, roles, links, mode)
  link_groups <- resolved$groups
  if (is.character(links)) roles <- .lookup_key_roles(roles, link_groups)
  .warn_tables_not_linked(resolved$lost)
  if (is.character(links)) .warn_links_undo_drop(roles, link_groups)
  seed <- .resolve_seed(seed)
  built <- with_rng_state(
    .link_seed(seed), .build_shared_maps(tables, roles, link_groups, mode)
  )
  link_groups <- built$groups
  shared_by_table <- built$shared_by_table

  if (!quiet) .report_links(link_groups)

  # With alias_names = TRUE every column is aliased except the linked join
  # keys, which keep their names so the set stays joinable.
  linked_cols <- unique(unlist(lapply(link_groups, `[[`, "name")))
  .check_set_alias_names(
    alias_names, unique(unlist(lapply(tables, names))),
    unlist(lapply(unname(cleaning), `[[`, "name_map")), linked_cols
  )

  recipes <- vector("list", length(tables))
  synth_tables <- vector("list", length(tables))
  audits <- vector("list", length(tables))
  names(recipes) <- names(synth_tables) <- names(audits) <- table_names

  # Each table draws from a stream of its own.
  table_seeds <- .table_seeds(seed, table_names)
  names(table_seeds) <- table_names

  shown <- list(numbers = list(), dates = list())
  for (nm in table_names) {
    aln <- .table_alias_names(
      alias_names, names(tables[[nm]]), linked_cols,
      dropped = roles[[nm]]$col[roles[[nm]]$action == "drop"]
    )
    # mask() validates the roles again; what that says has been said above.
    m <- suppressWarnings(mask(
      conformed[[nm]] %||% tables[[nm]],
      roles = roles[[nm]],
      mode = mode,
      seed = table_seeds[[nm]],
      alias_names = aln,
      conditional = conditional,
      ladder = ladder,
      grain = grain,
      allow_kept_outcome = allow_kept_outcome,
      noise = noise,
      .shared_maps = shared_by_table[[nm]],
      .cleaning = cleaning[[nm]]
    ), classes = c(
      "masque_all_keep", "masque_roles_mode_mismatch", "masque_real_values"
    ))
    cols <- .real_value_cols(
      roles[[nm]], tables[[nm]], mode, names(shared_by_table[[nm]]),
      name_map = cleaning[[nm]]$name_map
    )
    shown$numbers[[nm]] <- cols$numbers
    shown$dates[[nm]] <- cols$dates
    synth_tables[[nm]] <- synthetic(m)
    recipes[[nm]] <- .record_links_retained(
      recipe(m), names(shared_by_table[[nm]])
    )
    audits[[nm]] <- m@audit
  }

  # One warning for the set.
  if (any(lengths(unlist(shown, recursive = FALSE)))) {
    warning(warningCondition(
      .real_values_line(shown$numbers, shown$dates, mode),
      class = "masque_real_values"
    ))
  }

  link_record <- lapply(link_groups, function(g) {
    list(name = g$name, tables = g$tables, map = g$map)
  })

  rec_set <- masque_recipe_set(
    masque_version = as.character(utils::packageVersion("masque")),
    created_at     = Sys.time(),
    mode           = mode,
    seed           = if (is.integer(seed)) seed,
    key            = if (is.character(seed)) seed else character(),
    recipes        = recipes,
    links          = link_record,
    info           = info
  )

  masque_set(
    synthetic = synth_tables,
    recipe    = rec_set,
    mode      = mode,
    audit     = if (.shareable_mode(mode)) audits else NULL
  )
}

# The same refusal mask() gives: a misspelled argument must not vanish.
.refuse_unused_dots <- function(fn, ...) {
  if (!...length()) {
    return(invisible())
  }
  dot_names <- names(list(...))
  dot_names <- dot_names[nzchar(dot_names)]
  unused <- if (length(dot_names)) {
    .cli_literal(paste0(" ", paste0("`", dot_names, "`", collapse = ", ")))
  } else {
    ""
  }
  label <- if (...length() == 1L) "argument" else "arguments"
  cli::cli_abort(c(
    paste0("Unused ", label, unused, " passed to `", fn, "()`."),
    i = "Check for misspelled argument names."
  ), class = c("masque_unused_arg_refusal", "orchestra_refusal"))
}

# `info` names tables to set aside: each must be in the set, and at least one
# table must remain to mask.
.check_info <- function(info, table_names) {
  if (is.null(info)) {
    return(character())
  }
  if (!is.character(info) || anyNA(info)) {
    cli::cli_abort(
      "{.arg info} must be a character vector of table names.",
      class = c("masque_bad_info_refusal", "orchestra_refusal")
    )
  }
  unknown <- setdiff(info, table_names)
  if (length(unknown)) {
    cli::cli_abort(c(
      paste0(
        "{.arg info} names {cli::qty(length(unknown))}table{?s} not in ",
        "the set: {.val {unknown}}."
      ),
      i = "Tables: {.val {table_names}}."
    ), class = c("masque_bad_info_refusal", "orchestra_refusal"))
  }
  if (!length(setdiff(table_names, info))) {
    cli::cli_abort(
      "{.arg info} sets aside every table; nothing is left to mask.",
      class = c("masque_bad_info_refusal", "orchestra_refusal")
    )
  }
  unique(info)
}

# Hygiene hint, never a decision: a table named like documentation, or of at
# most three columns with one of long free text, is offered to `info =`.
.INFO_NAME_PATTERN <- paste0(
  "dictionar|read[ ._-]?me|notes|info|meta[ ._-]?data|code[ ._-]?book"
)

.hint_info <- function(tables) {
  looks <- vapply(names(tables), function(nm) {
    .looks_like_info(nm, tables[[nm]])
  }, logical(1L))
  hits <- names(tables)[looks]
  if (!length(hits)) {
    return(invisible())
  }
  cli::cli_inform(c(
    i = paste0(
      "{cli::qty(length(hits))}Table{?s} {.val {hits}} look{?s/} like ",
      "documentation."
    ),
    " " = paste0(
      "Name {cli::qty(length(hits))}{?it/them} in {.arg info} to set ",
      "{?it/them} aside: not masked and not written."
    )
  ), class = "masque_info_hint")
}

.looks_like_info <- function(nm, tab) {
  if (grepl(.INFO_NAME_PATTERN, nm, ignore.case = TRUE)) {
    return(TRUE)
  }
  if (ncol(tab) > 3L) {
    return(FALSE)
  }
  long_text <- vapply(tab, function(x) {
    if (!(is.character(x) || is.factor(x))) {
      return(FALSE)
    }
    x <- as.character(x[!is.na(x)])
    length(x) > 0L && stats::median(nchar(x)) >= 25
  }, logical(1L))
  any(long_text)
}

# Pull conform_table() results out of a list input: `input` with each one
# replaced by its data, and the conformance objects by table name.
.split_conformance <- function(input) {
  if (!is.list(input) || is.data.frame(input) ||
    inherits(input, "masque_conformance")) {
    return(list(input = input, conformed = list()))
  }
  is_cf <- vapply(input, inherits, logical(1L), what = "masque_conformance")
  conformed <- input[is_cf]
  input[is_cf] <- lapply(conformed, `[[`, "data")
  list(input = input, conformed = conformed)
}

# The shape half of the roles check, split out so it can run before the
# mode is inferred from the roles tables' provenance attribute.
.check_roles_shape <- function(roles) {
  if (!is.list(roles) || is.null(names(roles))) {
    cli::cli_abort(
      "`roles` must be a named list of roles tables.",
      class = c("masque_bad_roles_refusal", "orchestra_refusal")
    )
  }
  invisible(roles)
}

.check_roles_list <- function(roles, tables) {
  .check_roles_shape(roles)
  missing <- setdiff(names(tables), names(roles))
  if (length(missing)) {
    cli::cli_abort(
      "`roles` is missing table{?s}: {.val {missing}}.",
      class = c("masque_roles_missing_table_refusal", "orchestra_refusal")
    )
  }
}

# Cross-table links: a column of compatible kind, over the tables whose values
# overlap another's. `links` names the columns; FALSE turns links off. `lost`
# holds each shared column that some tables are not linked on, and why.
.resolve_links <- function(tables, roles, links, mode) {
  if (isFALSE(links)) {
    return(list(groups = list(), lost = list()))
  }

  name_tables <- list()
  for (nm in names(tables)) {
    for (col in names(tables[[nm]])) {
      name_tables[[col]] <- c(name_tables[[col]], nm)
    }
  }
  multi <- names(name_tables)[vapply(name_tables, length, integer(1L)) >= 2L]

  if (is.character(links)) {
    unknown <- setdiff(links, multi)
    if (length(unknown)) {
      cli::cli_abort(c(
        "`links` names column{?s} not shared across tables: {.val {unknown}}.",
        i = "Columns appearing in >= 2 tables: {.val {multi}}."
      ), class = c("masque_bad_links_refusal", "orchestra_refusal"))
    }
    multi <- links
  }

  named <- is.character(links)
  groups <- lost <- list()
  for (col in multi) {
    tabs <- name_tables[[col]]
    if (!named) {
      tabs <- tabs[!.stays_dropped(roles, tabs, col)]
      if (length(tabs) < 2L) next
    }
    family <- .link_families(tables, tabs, col)
    # No simulated column is linked unless asked: a shared alias map would keep
    # the real pattern of its values, and turn a measurement into labels.
    as_noise <- .has_action(roles, tabs, col, "noise")
    is_noise <- !named & as_noise &
      (identical(mode, "null") | family %in% "numbers")
    is_measured <- !named & .has_action(roles, tabs, col, "scramble") &
      family %in% "numbers"
    is_redrawn <- !named & .shareable_mode(mode) & family %in% "labels" &
      .rows_redrawn(roles, tabs, col)
    is_drawn <- is_noise | is_measured | is_redrawn
    vals <- lapply(tabs, function(nm) {
      unique(stats::na.omit(.level_key(tables[[nm]][[col]])))
    })
    linked <- .overlaps_another(vals, family, !is_drawn, !is_drawn)
    if (!any(linked) && named) {
      .refuse_link(col, if (anyDuplicated(stats::na.omit(family))) {
        "no value of it is shared between tables of one type"
      } else {
        "its type differs between tables, or is neither labels nor numbers"
      })
    }
    # One link per type, so that a kept number is not coded with the labels.
    for (f in unique(family[linked])) {
      groups <- c(groups, list(list(
        name = col, tables = tabs[linked & family %in% f]
      )))
    }

    # A simulated column is named when a coded or kept table shares its values,
    # or when it looks like a key that every table redraws.
    drawn_out <- .overlaps_another(vals, family, !is_drawn, is_drawn) |
      .overlaps_another(vals, family, is_redrawn & !as_noise) |
      .in_whole_number_lookup(tables, tabs, col, is_measured)
    left <- any(linked) & !linked & !drawn_out
    why <- rep(NA_character_, length(tabs))
    why[left] <- ifelse(family[left] %in% family[linked], "values", "type")
    why[drawn_out & is_measured] <- "measured"
    why[drawn_out & is_redrawn] <- "redrawn"
    why[drawn_out & as_noise] <- "noise"
    if (any(!is.na(why))) {
      why[!linked & .has_action(roles, tabs, col, "drop")] <- "dropped"
      out <- !is.na(why)
      lost <- c(lost, list(list(
        name = col, tables = tabs[out], why = why[out]
      )))
    }
  }
  list(groups = groups, lost = lost)
}

# TRUE for each table where `col` is dropped by the owner or for its personal
# name. A key dropped only by the default for identifiers and text is linked.
.stays_dropped <- function(roles, tabs, col) {
  vapply(tabs, function(nm) {
    r <- roles[[nm]]
    i <- match(col, r$col)
    if (!identical(r$action[i], "drop")) {
      return(FALSE)
    }
    personal <- (r$pii_suspected %||% .is_pii_name(r$col))[i] %in% TRUE
    pa <- attr(r, "proposed_actions")
    personal || !col %in% names(pa) || !identical(pa[[col]], "drop")
  }, logical(1L))
}

# "labels" or "numbers" for each table's column; NA for a type never linked.
.link_families <- function(tables, tabs, col) {
  kinds <- vapply(tabs, function(nm) col_kind(tables[[nm]][[col]]), character(1L))
  ifelse(
    kinds %in% .categorical_kinds(), "labels",
    ifelse(kinds %in% .numeric_kinds(), "numbers", NA_character_)
  )
}

# TRUE for each set of values in `among` that shares a value with another set of
# its family in `with`.
.overlaps_another <- function(vals, family, with, among = with) {
  vapply(seq_along(vals), function(i) {
    others <- with & family %in% family[i]
    others[i] <- FALSE
    among[i] && !is.na(family[i]) && any(vals[[i]] %in% unlist(vals[others]))
  }, logical(1L))
}

# TRUE for each of the tables in `among` that pairs with another as a lookup
# table and its user do: whole numbers, one row per value in one of the two, and
# all values of one found in the other. Flags, counts and scores repeat.
.in_whole_number_lookup <- function(tables, tabs, col, among) {
  vals <- lapply(tabs[among], function(nm) {
    x <- as.numeric(stats::na.omit(tables[[nm]][[col]]))
    if (all(x == round(x))) x
  })
  pairs <- function(x, y) {
    length(x) > 1L && length(y) > 1L &&
      (!anyDuplicated(x) || !anyDuplicated(y)) &&
      (all(x %in% y) || all(y %in% x))
  }
  out <- logical(length(tabs))
  out[among] <- vapply(seq_along(vals), function(i) {
    any(vapply(vals[-i], pairs, logical(1L), y = vals[[i]]))
  }, logical(1L))
  out
}

# Stop on a column named in `links` that no two tables can be linked on.
.refuse_link <- function(col, why) {
  cli::cli_abort(c(
    "`links` names {.val {col}}, which cannot be linked: {why}.",
    i = "Remove it from `links`, or give it one type and shared values."
  ), class = c("masque_bad_links_refusal", "orchestra_refusal"))
}

# One warning, whatever `quiet` says, for the shared columns of `lost`: the
# tables each is not linked in, and why.
.warn_tables_not_linked <- function(lost) {
  if (!length(lost)) {
    return(invisible())
  }
  reasons <- c(
    values = "its values match none of the linked tables",
    type = "its type differs from the linked tables",
    noise = "drawn as noise",
    measured = "simulated as a number",
    redrawn = "a covariate, so its rows are redrawn",
    dropped = "dropped from the clone"
  )
  quoted <- function(x) paste(encodeString(x, quote = "\""), collapse = ", ")
  lines <- vapply(lost, function(g) {
    by <- split(g$tables, factor(g$why, names(reasons)), drop = TRUE)
    parts <- paste0("in ", vapply(by, quoted, ""), ": ", reasons[names(by)])
    paste0(quoted(g$name), " is not linked ", paste(parts, collapse = "; "), ".")
  }, "")
  why <- unlist(lapply(lost, `[[`, "why"))
  # Each line is passed by reference: names may hold braces.
  bullets <- sprintf("{lines[[%d]]}", seq_along(lines))
  names(bullets) <- rep("x", length(bullets))
  cli::cli_warn(c(
    "The clone tables do not join on every column that the tables share.",
    bullets,
    i = if ("type" %in% why) {
      "Give a column one type in every table if the tables are to join on it."
    },
    i = if (any(c("noise", "measured", "redrawn") %in% why)) paste0(
      "If a column is a key, say so in every table that has it, with ",
      "{.code set_role(..., role = \"design\", action = \"alias\")}. ",
      "Convert a numeric key to a factor first."
    ),
    "!" = if (any(c("noise", "measured", "redrawn") %in% why)) paste0(
      "Do this for keys only. The clone then shows which rows share a value ",
      "of the column."
    ),
    i = "See the section on links in {.code ?mask_set}."
  ), class = "masque_table_not_linked")
}

# Warn about each column that `links` keeps, as codes, in a table whose roles
# drop it.
.warn_links_undo_drop <- function(roles, link_groups) {
  for (g in link_groups) {
    back <- g$tables[.stays_dropped(roles, g$tables, g$name)]
    if (length(back)) {
      cli::cli_warn(c(
        paste0(
          "{.arg links} names {.val {g$name}}, so it stays in {.val {back}} as ",
          "a coded key."
        ),
        i = "The roles there give it the action {.val drop}.",
        i = "To keep it out of a table, remove it from that table first."
      ), class = "masque_link_overrides_drop")
    }
  }
}

# TRUE for each of the tables where `col` has the action.
.has_action <- function(roles, tabs, col, action) {
  vapply(tabs, function(nm) {
    r <- roles[[nm]]
    isTRUE(any(r$action[r$col == col] == action))
  }, logical(1L))
}

# TRUE for each of the tables where mask() moves the labels of `col` between
# rows. A treatment, a design column and a key are coded in place instead.
.rows_redrawn <- function(roles, tabs, col) {
  vapply(tabs, function(nm) {
    r <- roles[[nm]]
    i <- match(col, r$col)
    r$action[i] %in% "noise" ||
      (r$action[i] %in% "scramble" && !r$role[i] %in% "treatment") ||
      (r$action[i] %in% "alias" && r$role[i] %in% "covariate")
  }, logical(1L))
}

# Shared alias map per link group, over the union of its values. A link kept
# unmasked in every table gets no map.
.build_shared_maps <- function(tables, roles, link_groups, mode) {
  shared_by_table <- stats::setNames(
    rep(list(list()), length(tables)), names(tables)
  )
  kept_groups <- list()
  coded <- integer()

  for (g in link_groups) {
    col <- g$name
    actions <- vapply(g$tables, function(nm) {
      r <- roles[[nm]]
      a <- r$action[r$col == col]
      if (length(a)) a else NA_character_
    }, character(1L))
    if (all(!is.na(actions) & actions == "keep")) next

    union_vals <- sort(unique(unlist(lapply(g$tables, function(nm) {
      .level_key(stats::na.omit(tables[[nm]][[col]]))
    }))), method = "radix")
    if (!length(union_vals)) next

    # A second link on the same name continues the numbering of the first.
    used <- sum(coded[names(coded) == col])
    coded <- c(coded, stats::setNames(length(union_vals), col))
    codes <- used + seq_along(union_vals)
    width <- max(3L, nchar(as.character(max(codes))))
    aliases <- sprintf(paste0("%s_K%0", width, "d"), col, codes)
    # Random assignment, as in alias_levels(): a sorted map could be inverted
    # from a public vocabulary.
    map <- stats::setNames(
      aliases[.alias_order(length(union_vals))], union_vals
    )

    g$map <- map
    kept_groups <- c(kept_groups, list(g))
    for (nm in g$tables) {
      shared_by_table[[nm]][[col]] <- map
    }
  }

  list(groups = kept_groups, shared_by_table = shared_by_table)
}

# A linked key is aliased by the shared map whatever its own action, so the
# recipe records it as aliased.
.record_links_retained <- function(rec, shared_cols) {
  if (!length(shared_cols)) {
    return(rec)
  }
  roles <- rec@roles
  roles$action[roles$col %in% shared_cols] <- "alias"
  rec@roles <- roles
  rec
}

# A key that is a covariate in one table reads as free text in its lookup table,
# where every label differs. It takes the covariate role there as well, so that
# audit_mask() grades its one-row labels.
.lookup_key_roles <- function(roles, link_groups) {
  for (g in link_groups) {
    role <- vapply(g$tables, function(nm) {
      roles[[nm]]$role[roles[[nm]]$col == g$name]
    }, character(1L))
    if (!"covariate" %in% role) next
    for (nm in g$tables[role == "text"]) {
      roles[[nm]]$role[roles[[nm]]$col == g$name] <- "covariate"
    }
  }
  roles
}

# Stop on a name in `alias_names` that no table has, showing the name it may
# stand for, and warn about a linked key, whose name stays.
.check_set_alias_names <- function(alias_names, cols, name_map, linked_cols) {
  if (!is.character(alias_names)) {
    return(invisible())
  }
  unknown <- setdiff(alias_names, cols)
  if (length(unknown)) {
    near <- vapply(unknown, function(nm) {
      if (nm %in% names(name_map)) {
        return(name_map[[nm]])
      }
      d <- utils::adist(nm, cols, ignore.case = TRUE)
      if (min(d) <= max(1, nchar(nm) %/% 4L)) cols[which.min(d)] else NA_character_
    }, character(1L))
    near <- unique(near[!is.na(near)])
    cli::cli_abort(c(
      paste0(
        "No table of the set has the column{?s} {.val {unknown}} given in ",
        "`alias_names`."
      ),
      i = if (length(near)) "Did you mean {.val {near}}?"
    ), class = c("masque_bad_alias_names_refusal", "orchestra_refusal"))
  }
  shown <- intersect(alias_names, linked_cols)
  if (length(shown)) {
    cli::cli_warn(
      paste0(
        "Linked key{?s} {.val {shown}} keep{?s/} {?its/their} real name{?s} ",
        "in the clone, so that the tables join."
      ),
      class = "masque_alias_names_linked"
    )
  }
}

# The columns of one table to alias. mask() refuses the name of a column that
# is not in the clone.
.table_alias_names <- function(alias_names, cols, linked_cols, dropped) {
  # mask() refuses a value that is neither.
  if (!isTRUE(alias_names) && !is.character(alias_names)) {
    return(alias_names)
  }
  targets <- if (isTRUE(alias_names)) cols else alias_names
  # Never alias the names of linked join keys - they must stay findable.
  setdiff(intersect(targets, cols), c(linked_cols, dropped))
}

.report_links <- function(link_groups) {
  if (!length(link_groups)) {
    cli::cli_alert_info("No cross-table links detected.")
    return(invisible())
  }
  cli::cli_h2(sprintf("Cross-table links (%d)", length(link_groups)))
  for (g in link_groups) {
    cli::cli_li(sprintf(
      "{.val %s} shared across {.val %s} - aliased consistently",
      .cli_literal(g$name), .cli_literal(paste(g$tables, collapse = ", "))
    ))
  }
}
