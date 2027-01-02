#' Propose role and action classifications for the columns of a data frame
#'
#' Generates a heuristic two-axis classification for every column of
#' `df`: a `role` (what the column *is*) and an `action` (what [mask()]
#' will *do* to it). The user is expected to inspect this table and edit
#' it - directly or via [set_role()] - before passing it to [mask()].
#'
#' @section The two axes:
#'
#' `role` describes the column and determines the *mechanics* of any
#' synthesis:
#'
#' \describe{
#'   \item{`design`}{Experimental / structural columns (site, block,
#'     rep, plot, year). Mechanics of `alias`: labels are substituted in
#'     place, structure intact.}
#'   \item{`treatment`}{Assignment columns (variety, genotype, dose).
#'     Labels are remapped in place - the assignment structure never
#'     moves. `scramble` = seeded label permutation; `alias` = opaque
#'     labels (`trt_001`).}
#'   \item{`outcome`}{Numeric response columns. `scramble` re-simulates
#'     via the Gaussian copula, jointly with scrambled numeric
#'     covariates. Multiple outcomes are supported.}
#'   \item{`covariate`}{Everything measured alongside. Numeric:
#'     copula re-simulation. Categorical: row permutation, plus opaque
#'     label aliasing under `alias`.}
#'   \item{`date`}{Date / POSIX / difftime columns. `scramble` row-
#'     permutes within the observed values; class and NA pattern are
#'     preserved.}
#'   \item{`id`}{Identifier columns. Never scrambled (that would break
#'     row linkage); `alias` substitutes opaque per-value labels in
#'     place, preserving linkage.}
#'   \item{`text`}{Free-text columns. `scramble` row-permutes; `alias`
#'     tokenises each distinct string.}
#'   \item{`other`}{Classes masque cannot synthesise (list columns,
#'     exotic S4, ...). Keep or drop only.}
#' }
#'
#' `action` sets the masking depth per column:
#'
#' \describe{
#'   \item{`keep`}{The column passes through with its values, class, factor
#'     levels, time zone and units. Other attributes, such as variable labels,
#'     are left out. [mask()] with `clean = "auto"` trims blanks around labels
#'     first.}
#'   \item{`noise`}{Outcome, covariate and date columns: replace the values
#'     with independent draws that use only a coarse summary of the column;
#'     categorical levels become codes. The default in null mode.}
#'   \item{`scramble`}{Re-simulate (numeric) or row-permute
#'     (categorical / date / text); original label vocabulary remains
#'     visible.}
#'   \item{`alias`}{Scramble where applicable, plus opaque label
#'     substitution - the vocabulary itself is hidden.}
#'   \item{`drop`}{Column excluded from the synthetic, in every mode.}
#' }
#'
#' The proposed `action` column is resolved for `mode`, so the table you
#' edit shows the actual masking plan. Re-assigning a column's role
#' with [set_role()] re-resolves its default action; a direct
#' `roles$role[...] <- ...` edit leaves `action` untouched (set it to
#' `NA` to have [mask()] re-resolve the default).
#'
#' @section Default classification rules, applied in order:
#'
#' The actions below are those of `"local"` and `"collaborate"` mode. In the
#' default `"null"` mode every outcome, covariate and date column takes
#' `noise`, categorical design columns and treatments take `alias`, numeric
#' design columns take `keep`, and id, text and unsupported columns take
#' `drop`.
#'
#' 1. PII-pattern column names (`contact`, `email`, `phone`, `postcode`,
#'    `ssn`, `password`, `owner`, `farmer`, `operator`, etc.) and names that
#'    hold a coordinate word (`gps`, `lat`, `latitude`, `lon`, `long`,
#'    `longitude`, `easting`, `utm`, as in `site_lat`, `lat_dd` or `Lat1`) ->
#'    `pii_suspected = TRUE` and action `drop` in **every** mode.
#'    Re-role deliberately if the column must survive. `x`, `y`, `coord_x`,
#'    `east` and `north` are not matched, because field layouts use them for
#'    plot positions.
#' 2. Date / POSIXct / difftime columns -> role `date`, action `scramble`
#'    (row permutation). Convert POSIXlt with [as.POSIXct()] first.
#' 3. ID-pattern names (the word `id`, as in `plot_id`, `id_plot` or
#'    `PatientID`) -> role `id`; kept in local mode, dropped in null and
#'    collaborate mode.
#' 4. Design-pattern names (`rep`, `block`, `row`, `col(umn)?`,
#'    `range`, `plot(no)?`, `site`, `site_name`, `trial_site`,
#'    `env(ironment)?`, `trial`, `year`, `season`, `colrep`, `tos`; the
#'    two-word names also spaced or dotted, as in `Site Name` and
#'    `Site.Name`) -> role `design`, action `keep`. In collaborate mode text
#'    labels in a column named as a site, trial or environment take `alias`:
#'    each place gets a code and the layout stays. Use
#'    `set_role(roles, "site", action = "keep")` to show the real names.
#' 5. Treatment-pattern names (`treatment`, `variety`, `cultivar`,
#'    `genotype`, `^trt`, and `dose` as the whole name) -> role
#'    `treatment`; kept in local mode, aliased in collaborate mode.
#' 6. Numeric columns with an outcome-pattern name (`yield`, `yield_t_ha`,
#'    `Yield..t.ha.`, `grain_yield`, `response`, `outcome`) -> role
#'    `outcome`, action `scramble`.
#' 7. Character columns whose distinct values number more than half the
#'    rows -> role `text`; kept in local mode, dropped in collaborate mode.
#'    Missing cells count as rows, so a comment column that is more than half
#'    empty is not recognised: give it the role `text` yourself.
#' 8. Unsupported classes -> role `other`, action `keep`, with a note.
#' 9. Everything else -> role `covariate`, action `scramble`, or `alias` for
#'    labels in collaborate mode. Re-role other response variables as `outcome`.
#'
#' No outcome is required: with no column roled `outcome`, the copula
#' simply re-simulates all scrambled numeric columns jointly.
#'
#' [propose_roles()] also calls [detect_design()] by default
#' (`detect = TRUE`), which suggests roles from the structure of the table.
#' The design summary is kept as `attr(roles, "design")`. Pass
#' `detect = FALSE` for the name-only heuristic.
#'
#' In local mode the suggestions are applied. In null and collaborate mode a
#' column whose name is not a design or treatment name keeps its proposed role
#' when the suggestion is a treatment or a design column that would be kept,
#' because either would leave the column's values, or their pattern over the
#' rows, in the clone. A farm or region column is such a case in collaborate
#' mode when detection is unsure that it is an environment: its labels are coded
#' and shuffled between rows until you confirm it. The column's note names the suggestion, and a
#' `masque_detected_role_not_applied` warning gives the [set_role()] call that
#' applies it. [mask_set()] and [masque()] give one such warning for a whole
#' set, with the calls for each table. A genotype column called `gen` is a common case: confirm it with
#' `set_role(roles, "gen", role = "treatment")`, or its values are redrawn. The
#' same holds when a table proposed in local mode is used in another mode. There,
#' confirm the role with [set_role()] too: writing the same role into
#' `roles$role` leaves the table as it was proposed.
#'
#' For a column without a treatment-pattern name, a treatment hint from the
#' design rules is applied only when the column is crossed with a design
#' column: a design-pattern name, a column roled `design`, or a detected
#' environment. A column with one value per level of a design
#' column is a unit-level covariate and is never promoted. Hints that fail
#' are listed in `attr(roles, "design")@recommended_roles` with
#' `auto_apply = FALSE` and the reason.
#'
#' @section Multi-environment trials:
#'
#' Since masque 0.9.1, high-confidence environment columns detected by
#' [detect_design()] are promoted to role `design`. In local mode their values
#' remain byte-identical. In null and collaborate mode categorical
#' environment labels default to `alias`, which hides the vocabulary and keeps
#' which rows share an environment. The codes are given out at random, so the
#' order of the levels changes. Numeric environment columns default to `keep` and
#' raise a `masque_environment_disclosure` warning for explicit review.
#'
#' In collaborate mode a weak or competing environment candidate with labels
#' never changes the role of its column. The column is coded as an ordinary
#' covariate and its rows are shuffled. The `masque_detected_role_not_applied`
#' warning gives the call that codes it in place instead, with
#' `role = "design", action = "alias"`. State the action, since `design` alone
#' keeps the real names. In the default mode such a column is coded in place.
#' Inspect `attr(roles, "design")` for what was found. Preserving environment allocation does
#' not imply that synthesised outcomes preserve treatment-by-environment
#' effects.
#' An explicitly chosen action is pinned and is not overwritten by a later
#' design-role promotion.
#'
#' @param df A data frame. Must have at least one column.
#' @param mode The masking mode the table is being prepared for:
#'   `"null"` (default), `"local"` or `"collaborate"`. Stored as
#'   `attr(roles, "mode")` and used to resolve default actions.
#' @param detect Logical scalar (default `TRUE`). When `TRUE`, run
#'   [detect_design()] and overlay its recommended role hints.
#'
#' @return A data.table with one row per column: `col`, `role`, `action`,
#'   `kind` (storage kind: `numeric`, `integer`, `factor`, `character`,
#'   `logical`, `date`, `datetime`, `other`), `freq_or_range`,
#'   `pii_suspected`, and `notes`. The target mode is stored as
#'   `attr(roles, "mode")`.
#'
#' @examples
#' propose_roles(iris)
#' propose_roles(iris, mode = "local")
#' propose_roles(iris, mode = "collaborate")
#'
#' met <- expand.grid(
#'   env = factor(c("E1", "E2")),
#'   rep = factor(seq_len(2L)),
#'   gen = factor(c("G1", "G2", "G3"))
#' )
#' propose_roles(met, mode = "collaborate")[, c("col", "role", "action")]
#'
#' @seealso [set_role()] to edit; [roles_validate()] for the fail-closed
#'   validation applied at `mask()` time.
#'
#' @export
propose_roles <- function(df, mode = c("null", "local", "collaborate"),
                          detect = TRUE) {
  if (!is.data.frame(df)) {
    cli::cli_abort("`df` must be a data frame; got {.cls {class(df)[1]}}.")
  }
  if (ncol(df) == 0L) {
    cli::cli_abort("`df` has no columns.")
  }
  mode <- match.arg(mode)

  rows <- lapply(names(df), function(nm) {
    classify_one_column(nm, df[[nm]], mode)
  })
  roles <- data.table::as.data.table(do.call(
    rbind.data.frame,
    c(rows, list(stringsAsFactors = FALSE))
  ))
  attr(roles, "mode") <- mode
  attr(roles, "proposed_actions") <- stats::setNames(roles$action, roles$col)

  # Structural overlay: detect_design() consumes the name-based proposal.
  # Need at least 2 rows for detection to be meaningful.
  if (isTRUE(detect) && nrow(df) >= 2L) {
    ds <- detect_design(df, roles = roles)
    rec <- ds@recommended_roles
    if (nrow(rec) > 0L) {
      by_name <- roles
      roles <- .overlay_recommended_roles(roles, rec, mode)
      attr(roles, "detected_roles") <- .detected_record(rec, by_name, roles)
    }
    .warn_environment_disclosure(roles, rec, mode)
    attr(roles, "design") <- ds
  }
  .note_grain(roles, df, mode)
}

# Notes each column mask() would synthesise once per design unit.
.note_grain <- function(roles, df, mode) {
  for (g in .detect_grain(df, roles)) {
    if (.shareable_mode(mode) && g$n_observed < .MIN_STRATUM &&
      !.all_noise(g$cols, roles)) {
      next
    }
    unit <- paste(g$unit, collapse = ":")
    idx <- match(g$cols, roles$col)
    hint <- sprintf("Constant within %s; synthesised per %s.", unit, unit)
    data.table::set(roles, i = idx, j = "notes",
                    value = paste(roles$notes[idx], hint))
  }
  roles
}

# The confident recommendations beside each column's proposal before and after
# them, so that roles_validate() can apply them under another mode's rules.
.detected_record <- function(rec, before, after) {
  rec <- as.data.frame(rec)
  auto <- rec$auto_apply %||% rep(TRUE, nrow(rec))
  rec <- rec[auto %in% TRUE & rec$col %in% before$col, , drop = FALSE]
  i <- match(rec$col, before$col)
  rec$was_role <- before$role[i]
  rec$was_action <- before$action[i]
  rec$was_notes <- before$notes[i]
  rec$now_role <- after$role[match(rec$col, after$col)]
  rec
}

# Apply detect_design()'s recommended roles: set the role, re-resolve its
# default action and extend the notes. Rows are never added or dropped.
.overlay_recommended_roles <- function(roles, rec, mode) {
  withheld <- integer()
  for (i in seq_len(nrow(rec))) {
    col_i <- rec$col[i]
    role_i <- rec$role[i]
    row_idx <- which(roles$col == col_i)
    if (length(row_idx) != 1L) next
    if (.detected_role_withheld(rec, i, roles, row_idx, mode)) {
      withheld <- c(withheld, i)
      next
    }
    if ("auto_apply" %in% names(rec) && !isTRUE(rec$auto_apply[i])) next
    pa <- attr(roles, "proposed_actions")
    action_pinned <- !is.null(pa) && col_i %in% names(pa) &&
      !identical(roles$action[row_idx], unname(pa[[col_i]]))
    if (action_pinned) next

    old_role <- roles$role[row_idx]
    roles$role[row_idx] <- role_i
    tracks_default <- !is.null(pa) && (
      col_i %in% names(pa) &&
        identical(roles$action[row_idx], unname(pa[[col_i]]))
    )
    if (tracks_default) {
      roles$action[row_idx] <- .recommended_action(
        rec, i, roles$kind[row_idx], mode
      )
    }
    if (!is.null(pa) && tracks_default) {
      pa[[col_i]] <- roles$action[row_idx]
      attr(roles, "proposed_actions") <- pa
    }
    reason <- if ("reason" %in% names(rec)) rec$reason[i] else ""
    roles$notes[row_idx] <- sprintf(
      "detect_design: %s -> %s; %s (was: %s)",
      old_role, role_i, reason, roles$notes[row_idx]
    )
  }
  if (length(withheld)) {
    cols <- rec$col[withheld]
    idx <- match(cols, roles$col)
    roles$notes[idx] <- sprintf(
      "detect_design suggests %s, not applied in %s mode. (was: %s)",
      rec$role[withheld], mode, roles$notes[idx]
    )
    .warn_detected_not_applied(
      cols, rec$role[withheld], mode,
      actions = ifelse(
        rec$role[withheld] == "design" &
          roles$kind[idx] %in% .categorical_kinds(), "alias", ""
      )
    )
  }
  roles
}

# The action a recommended role takes in `mode` for a column of `kind`.
.recommended_action <- function(rec, i, kind, mode) {
  action_field <- switch(mode,
    collaborate = "action_collaborate",
    local = "action_local",
    NA_character_
  )
  if (action_field %in% names(rec)) {
    rec[[action_field]][i]
  } else {
    .default_action(rec$role[i], kind, mode, col = rec$col[i])
  }
}

# TRUE when a shareable mode leaves a detected role unapplied: a treatment, a
# kept design column or a held-back role, on a column with no such name. A
# number or a date suggested as an environment is applied.
.detected_role_withheld <- function(rec, i, roles, row_idx, mode) {
  if (!.shareable_mode(mode) ||
    !all(c("source", "auto_apply") %in% names(rec))) {
    return(FALSE)
  }
  col_i <- rec$col[i]
  role_i <- rec$role[i]
  place <- rec$source[i] != "design_rule"
  if ((place && !roles$kind[row_idx] %in% .categorical_kinds()) ||
    matches_pattern(col_i, DESIGN_PATTERN) ||
    matches_pattern(col_i, TREATMENT_PATTERN)) {
    return(FALSE)
  }
  if (!isTRUE(rec$auto_apply[i])) {
    return(TRUE)
  }
  identical(role_i, "treatment") || (
    identical(role_i, "design") && identical(
      .recommended_action(rec, i, roles$kind[row_idx], mode), "keep"
    )
  )
}

# Proposed roles for each table of a set, with one warning for the whole set.
# Columns are named there as in the source, before `name_maps` repaired them.
.propose_set_roles <- function(tables, name_maps, mode, detect = TRUE) {
  .roles_per_table(
    names(tables), mode,
    roles_of = function(nm) {
      propose_roles(tables[[nm]], mode = mode, detect = detect)
    },
    source_names = function(nm, cols) {
      i <- match(cols, name_maps[[nm]])
      ifelse(is.na(i), cols, names(name_maps[[nm]])[i])
    }
  )
}

# The owner's roles tables of a set, validated for `mode` with one warning for
# the whole set. `aligned` holds them under the repaired column names.
.validate_set_roles <- function(roles, aligned, tables, mode) {
  .roles_per_table(
    names(tables), mode,
    roles_of = function(nm) {
      roles_validate(aligned[[nm]], tables[[nm]], mode = mode)
    },
    source_names = function(nm, cols) {
      roles[[nm]]$col[match(cols, aligned[[nm]]$col)]
    },
    supplied = TRUE
  )
}

.roles_per_table <- function(table_names, mode, roles_of, source_names,
                             supplied = FALSE) {
  held <- list()
  roles <- lapply(stats::setNames(nm = table_names), function(nm) {
    withCallingHandlers(
      roles_of(nm),
      masque_detected_role_not_applied = function(w) {
        held[[nm]] <<- data.frame(
          table = nm, col = source_names(nm, w$cols), suggested = w$suggested,
          action = w$actions
        )
        invokeRestart("muffleWarning")
      }
    )
  })
  if (length(held)) {
    held <- do.call(rbind, held)
    .warn_detected_not_applied(
      held$col, held$suggested, mode, held$table, supplied, held$action
    )
  }
  roles
}

# Warn that detected roles were left unapplied, with the call applying each.
# `actions` holds the action a call must state, or "": a design role alone would
# keep real labels.
# `tables` gives the table of each column when the call masks a set, and
# `supplied` says that the owner has the roles tables of the set already.
.warn_detected_not_applied <- function(cols, suggested, mode, tables = NULL,
                                       supplied = FALSE, actions = "") {
  in_set <- !is.null(tables)
  target <- if (in_set) {
    sprintf("roles[[%s]]", encodeString(tables, quote = "\""))
  } else {
    "roles"
  }
  actions <- rep_len(actions, length(cols))
  calls <- sprintf(
    "set_role(%s, %s, role = \"%s\"%s)",
    target, encodeString(cols, quote = "\""), suggested,
    ifelse(nzchar(actions), sprintf(", action = \"%s\"", actions), "")
  )
  lines <- if (in_set) {
    c(
      if (!supplied) {
        sprintf("roles <- lapply(read_set(input), propose_roles, mode = \"%s\")", mode)
      },
      paste(target, "<-", calls)
    )
  } else {
    calls
  }
  shown <- unique(cols)
  text <- cli::format_warning(c(
    paste0(
      "Detection suggests a role for {.field {shown}} that {.val {mode}} ",
      "mode does not apply on its own."
    ),
    i = paste0(
      "A detected treatment or kept design column leaves its values, or ",
      "their row-by-row pattern, in the clone. Until you apply it, the column ",
      "is masked as an ordinary one and loses its place in the layout."
    ),
    i = if (in_set) {
      paste0(
        "To apply one after review, edit the roles tables of the set and ",
        "pass them as {.arg roles}:"
      )
    } else {
      "To apply one after review:"
    }
  ))
  # The calls stay outside cli, which would wrap a long name inside its quotes.
  warning(warningCondition(
    paste(c(text, paste0("  ", lines)), collapse = "\n"),
    class = "masque_detected_role_not_applied",
    cols = cols, suggested = suggested, calls = calls, tables = tables,
    actions = actions
  ))
}

.warn_environment_disclosure <- function(roles, rec, mode) {
  if (!.shareable_mode(mode) || nrow(rec) == 0L) {
    return(invisible(NULL))
  }
  required <- c("col", "source", "auto_apply", "action_collaborate")
  if (!all(required %in% names(rec))) {
    return(invisible(NULL))
  }
  env_cols <- rec$col[
    rec$source == "environment_auto" & rec$auto_apply &
      rec$action_collaborate == "keep"
  ]
  env_cols <- intersect(env_cols, roles$col[
    roles$kind %in% .numeric_kinds() & roles$action == "keep"
  ])
  if (length(env_cols) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    paste0(
      "Numeric environment column{?s} {.field {env_cols}} remain{?s/} ",
      "{.val keep} in ", mode, " mode."
    ),
    "i" = paste0(
      "This preserves environment structure but may disclose year or other ",
      "numeric labels; review before release."
    ),
    "i" = paste0(
      "To hide the values, convert the column to a factor in the data and ",
      "re-run {.fun propose_roles}, which proposes {.val alias} for a ",
      "categorical environment; or set its action to {.val drop}."
    )
  ), class = "masque_environment_disclosure")
  invisible(NULL)
}

# Internal: classify a single column and return a single-row data.frame.
classify_one_column <- function(nm, x, mode = "local") {
  kind <- col_kind(x)
  is_pii <- .is_pii_name(nm)
  collab <- identical(mode, "collaborate")
  null <- identical(mode, "null")

  if (is_pii) {
    role <- if (kind %in% c("character", "factor")) {
      "text"
    } else if (kind %in% .date_kinds()) {
      "date"
    } else if (kind == "other") {
      "other"
    } else {
      "covariate"
    }
    action <- "drop"
    notes <- paste0(
      "PII pattern in column name -> drop in every mode (flagged); ",
      "re-role deliberately to retain."
    )
  } else if (kind %in% .date_kinds()) {
    role <- "date"
    action <- .default_action(role, kind, mode)
    notes <- if (null) {
      paste0(
        "Date/time column -> independent draws within its approximate ",
        "range; class and NA pattern preserved."
      )
    } else {
      paste0(
        "Date/time column -> row-permuted; class and NA pattern ",
        "preserved. Use keep to leave untouched."
      )
    }
  } else if (.is_id_name(nm)) {
    role <- "id"
    action <- .default_action(role, kind, mode)
    notes <- if (null) {
      "ID-pattern name -> dropped in null mode; alias to keep linkage."
    } else if (collab) {
      "ID-pattern name -> dropped in collaborate; alias to keep linkage."
    } else {
      "ID-pattern name -> kept in local mode; alias to hide values."
    }
  } else if (matches_pattern(nm, DESIGN_PATTERN)) {
    role <- "design"
    action <- .default_action(role, kind, mode, col = nm)
    notes <- if (identical(action, "alias")) {
      "Design-pattern name -> design (structure exact, labels coded)."
    } else {
      "Design-pattern name -> design (byte-identical)."
    }
  } else if (matches_pattern(nm, TREATMENT_PATTERN)) {
    role <- "treatment"
    action <- .default_action(role, kind, mode)
    notes <- if (collab || null) {
      "Treatment-pattern name -> labels aliased."
    } else {
      "Treatment-pattern name -> passes through in local mode."
    }
  } else if (kind %in% .numeric_kinds() &&
    matches_pattern(nm, OUTCOME_PATTERN)) {
    role <- "outcome"
    action <- .default_action(role, kind, mode)
    notes <- if (null) {
      "Outcome-pattern name -> outcome (independent draws)."
    } else {
      "Outcome-pattern name -> outcome (re-simulated)."
    }
  } else if (kind == "character" && is_free_text(x)) {
    role <- "text"
    action <- .default_action(role, kind, mode)
    notes <- if (collab || null) {
      "High-cardinality character (likely free text) -> dropped."
    } else {
      "High-cardinality character (likely free text) -> kept in local."
    }
  } else if (kind == "other") {
    role <- "other"
    action <- .default_action(role, kind, mode)
    notes <- if (identical(action, "drop")) {
      "Unsupported class -> dropped; set action keep to retain as-is."
    } else {
      "Unsupported class -> kept as-is; set action drop to remove."
    }
  } else {
    role <- "covariate"
    action <- .default_action(role, kind, mode)
    notes <- paste0(
      "Default -> covariate; re-role to outcome if response variable, ",
      "or set action keep to leave untouched."
    )
  }

  data.frame(
    col = nm,
    role = role,
    action = action,
    kind = kind,
    freq_or_range = summarise_kind(x, kind),
    pii_suspected = is_pii,
    notes = notes,
    stringsAsFactors = FALSE
  )
}

col_kind <- function(x) {
  if (inherits(x, c("POSIXct", "POSIXlt"))) {
    return("datetime")
  }
  if (inherits(x, "Date")) {
    return("date")
  }
  if (inherits(x, "difftime")) {
    return("datetime")
  }
  if (is.logical(x)) {
    return("logical")
  }
  if (is.factor(x)) {
    return("factor")
  }
  if (is.integer(x)) {
    return("integer")
  }
  if (is.numeric(x)) {
    return("numeric")
  }
  if (is.character(x)) {
    return("character")
  }
  "other"
}

is_free_text <- function(x, threshold = 0.5) {
  n <- length(x)
  if (n == 0L) {
    return(FALSE)
  }
  k <- length(unique(stats::na.omit(x)))
  k / n > threshold
}

# Pattern constants. Tested in test-propose_roles.R.
ID_PATTERN <- "(\\bid\\b|_id$|^id_)"
DESIGN_PATTERN <- paste0(
  "(^rep[0-9]*$|^block$|^row$|^col(umn)?$|^range$|^plot(no)?$|^site$|",
  "^site[ ._]?name$|^trial[ ._]?site$|",
  "^env(ironment)?$|^trial(_?acronym)?$|^year$|^season$|^colrep$|^tos$)"
)
# The design names that stand for a place or a trial.
PLACE_PATTERN <- paste0(
  "^(site|site[ ._]?name|trial[ ._]?site|env(ironment)?|trial(_?acronym)?)$"
)
TREATMENT_PATTERN <- "(treatment|^variety|^cultivar|genotype|^trt|^dose$)"
OUTCOME_PATTERN <- "(^(grain[ ._]?)?yield([ ._].*)?$|^response$|^outcome$)"
PII_PATTERN <- paste0(
  "(contact|email|phone|address|postcode|postal|^zip|ssn|dob|",
  "birth_?(date|day)|date_of_birth|medicare|^mobile(_(no|number|phone))?$|",
  "password|secret|api[_-]?key|owner|farmer|operator|customer)"
)
# Read on .name_words(). `x`, `y` and `coord_x` are left out: field layouts use
# them for plot positions.
COORD_NAME_PATTERN <- paste0(
  "(gps|latitude|longitude|easting|northing|geohash|",
  "(^|_)(lat|lon|lng|latlong?|(lat|lon|long)(deg|dd)|utm[enxy]?|wgs)(_|$)|",
  "(^|_)long(_(deg|degrees?|dd|dms|dec|decimal|[xyewm]|[0-9]+))?_?$)"
)
# Read on the name as written: `long` set off by spaces, dots or brackets.
LONG_WORD_PATTERN <- "\\blong\\b(?![^[:alnum:]]*term)"

# A name in lower case with one underscore between its words: a change from
# letter to digit or from lower to upper case starts a word.
.name_words <- function(nm) {
  x <- gsub("([a-z0-9])([A-Z])", "\\1_\\2", nm, perl = TRUE)
  x <- gsub("([A-Za-z])([0-9])", "\\1_\\2", x, perl = TRUE)
  x <- gsub("([0-9])([A-Za-z])", "\\1_\\2", x, perl = TRUE)
  tolower(gsub("[^[:alnum:]]+", "_", x))
}

.is_coord_name <- function(nm) {
  matches_pattern(.name_words(nm), COORD_NAME_PATTERN) |
    matches_pattern(nm, LONG_WORD_PATTERN)
}

.is_id_name <- function(nm) {
  matches_pattern(nm, ID_PATTERN) | matches_pattern(.name_words(nm), ID_PATTERN)
}

.is_place_name <- function(nm) {
  matches_pattern(nm, PLACE_PATTERN)
}

# Personal data by name, a position included.
.is_pii_name <- function(nm) {
  matches_pattern(nm, PII_PATTERN) |
    matches_pattern(.name_words(nm), PII_PATTERN) | .is_coord_name(nm)
}

matches_pattern <- function(nm, pat) {
  grepl(pat, nm, ignore.case = TRUE, perl = TRUE)
}

summarise_kind <- function(x, kind) {
  switch(kind,
    "numeric" = ,
    "integer" = {
      r <- suppressWarnings(range(x, na.rm = TRUE))
      if (all(is.finite(r))) sprintf("[%g, %g]", r[1], r[2]) else "[all NA]"
    },
    "factor" = sprintf("n=%d levels", nlevels(x)),
    "character" = sprintf("n=%d unique", length(unique(stats::na.omit(x)))),
    "logical" = {
      tbl <- table(x, useNA = "no")
      paste(names(tbl), tbl, sep = "=", collapse = ", ")
    },
    "date" = ,
    "datetime" = {
      r <- suppressWarnings(range(x, na.rm = TRUE))
      if (all(is.finite(unclass(r)))) {
        sprintf("[%s, %s]", format(r[1]), format(r[2]))
      } else {
        "[all NA]"
      }
    },
    "other" = paste(class(x), collapse = "/")
  )
}
