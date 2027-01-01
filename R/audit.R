#' Audit a masque object for leakage and shareability risks
#'
#' Returns a per-column audit data.table, with table-level checks attached, and
#' prints a severity-grouped report.
#' Auto-runs in `mode = "null"` and `mode = "collaborate"` at [mask()] time and stores the
#' result on the masque object (`m@audit`). Pass the original data frame via
#' `original` to audit a local-mode clone, or to audit any clone again.
#' A null-mode clone is graded on the same scale as a collaborate clone:
#' wherever a rule below names collaborate mode, it applies to null mode too.
#'
#' Each row of the returned data.table holds:
#'
#' \itemize{
#'   \item `col`: column name in the original.
#'   \item `role`: assigned role.
#'   \item `kind`: storage kind.
#'   \item `leakage_class`: `low`, `medium`, or `high`.
#'   \item `n_unique_levels`: distinct non-NA values (categorical only).
#'   \item `freq_min`: minimum per-level frequency (categorical and linked
#'     columns only).
#'   \item `exact_match_pct`: percentage of synthetic cells equal to the
#'     original cell (numeric only; cell-by-cell).
#'   \item `na_pct`: percentage of NA cells in the original column.
#'   \item `na_pattern_uniqueness`: fraction of rows in the original with
#'     a globally unique NA pattern (one number per data frame, repeated
#'     on every row).
#'   \item `alias_status`: `aliased`, `permuted`, `passthrough`, or
#'     `dropped`.
#'   \item `notes`: short human summary.
#'   \item `same_row_pct`: percentage of rows where the clone value equals
#'     the original value in the same row, read back through the level map
#'     (categorical, logical, date and two-valued numeric columns).
#'   \item `baseline_pct`: the same share expected by chance, under a random
#'     permutation of the original column: \eqn{100 \sum_k p_k^2} over its
#'     level frequencies (within the conditioning strata for a scrambled
#'     numeric column of a conditional clone).
#'   \item `excess_pct`: `same_row_pct - baseline_pct`.
#' }
#'
#' The table-level checks sit in `attr(audit, "joint")`, a data.table with
#' one row per check (`check`, `cols`, `observed`, `baseline`, `excess`,
#' `sd`, `leakage_class`, `notes`). Each baseline comes from independent
#' permutations of the original content columns (outcomes, covariates,
#' dates, kept text), drawn under a fixed internal seed that leaves the
#' caller's random number stream untouched; design, treatment, id, aliased
#' text and linked columns are held fixed:
#'
#' \itemize{
#'   \item `same_row_joint`: rows whose every content column equals the
#'     original row.
#'   \item `whole_row`: clone rows equal to some original row on every
#'     retained column. A number moved by the jitter of a collaborate clone is
#'     read at the precision the original was recorded to.
#'   \item `rare_cross`: in the cross of visible (not aliased) categorical
#'     covariates and outcomes, clone cells holding one row whose
#'     combination is also a single row in the original.
#'   \item `unit_sizes`: a note, never graded, when design units differ in
#'     size, since the multiset of sizes can link a clone to a public trial
#'     list.
#' }
#'
#' Classification heuristics:
#'
#' \itemize{
#'   \item Retained PII-pattern column -> `high`.
#'   \item Outcome with action `keep` in collaborate -> `high`, or `medium`
#'     when [mask()] was called with `allow_kept_outcome = TRUE`, which the
#'     recipe records.
#'   \item Free text left as it is or only shuffled in collaborate ->
#'     `medium`, since every real string is visible.
#'   \item Treatment unaliased in collaborate -> `high`. A numeric treatment
#'     (a dose) is aliased like a categorical one.
#'   \item Categorical or linked covariate with a frequency-1 level in
#'     collaborate -> `high`. So is one with a level whose rows are all one real
#'     row listed again: they are equal on every column of the clone, and their
#'     other covariates and outcomes occur with no other level. Repeated rows
#'     are missed where those columns do not tell the row apart, as when
#'     every visit of a patient shows only a town and a sex, and where any
#'     column differs between the rows, such as a visit number.
#'   \item Covariate or outcome linked across the tables of a set, which
#'     [mask_set()] does when `links` names it -> `medium`.
#'   \item Outcome with exact-match-pct > 1\% in collaborate -> `medium`.
#'   \item Numeric covariate with exact-match-pct > 5\% in collaborate ->
#'     `medium`.
#'   \item Two-valued numeric columns skip the two exact-match rules: a 0/1
#'     column matches its own cell about half the time by chance. So do
#'     columns synthesised once per design unit (see `grain` in [mask()])
#'     and whole-valued numeric covariates, which repeat real values by
#'     construction; all three are graded on `excess_pct` instead.
#'   \item Content column whose `excess_pct` is at least 10 points and four
#'     binomial standard deviations in collaborate -> `medium`.
#'   \item Joint match excess of at least 20 points and four permutation
#'     standard deviations -> `high` (5 points -> `medium`). `whole_row` is
#'     also `high` when the real rows cover at least half of the room between
#'     chance and 100 per cent, with an excess of at least two rows and four standard
#'     deviations: where yes is rare, chance alone finds most rows. A yes/no
#'     column with a single yes cannot be judged, so look at that row yourself.
#'     Rare-cross excess of at least 3 cells and four standard deviations -> `high`
#'     (1 cell and three -> `medium`). Two closely related
#'     measurements recorded to one decimal often reach `high`, because the
#'     clone repeats more real rows than a fresh sample would: give one the
#'     action `noise`, use the default mode, or review the clone and pass
#'     `allow_high = TRUE` to the writer. The chance share of `whole_row` and
#'     `same_row_joint` ignores the relation between columns, so three or more
#'     related yes/no columns (0/1), or rating scores stored as numbers, can
#'     reach `high` with no row copied; six strongly related ones often do. Use the default mode for such a table, or review the clone as
#'     above. In collaborate mode
#'     these verdicts raise `masque_high_leakage` and block package-managed
#'     writers; in local mode they are reported in the notes and graded `low`.
#'   \item Ignore column retained in local -> `low` (informational).
#' }
#'
#' A column constant within a design unit that was synthesised row by row
#' (`grain = FALSE`, or a collaborate grain with fewer than five units) carries
#' a note saying the clone does not keep that grain. With fewer than five units
#' and the action `scramble`, the few real values can be read from the clone, and
#' the column is graded `medium` in collaborate. So is a scrambled column
#' of decimal numbers that is constant within a design unit and has fewer than
#' five different values, which show roughly. A few whole numbers over five or
#' more units show almost exactly and are graded `low`, because codes and scores
#' repeat by nature.
#'
#' The grade of a re-simulated number compares rows. A shift on a design level
#' of three or four rows, with within-level noise as large as the signal, can
#' grade low while the correlation of the level means stays near 0.85. A low
#' class means the rows are not copies. It does not mean the level means are
#' hidden.
#'
#' As a reference point, a collaborate-mode clone of `agridat::besag.met`
#' (yield as the outcome, design columns kept) scores `low` on every
#' column, and none of its yields equals the original value.
#'
#' @param m A `masque` object from [mask()], or a `masque_set` from
#'   [mask_set()].
#' @param original Optional. The original data frame for a `masque`; for a
#'   `masque_set`, a named list holding the original table of every table in the
#'   set. When given, the audit is computed again from it. Without it the
#'   stored audit is returned. Required for a local-mode clone, which has no
#'   stored audit. It must be the table the clone was made from, which is not
#'   checked. The writers use the stored audit.
#' @param print Logical; if TRUE (default), print a styled report.
#'
#' @return The audit data.table, returned invisibly. For a `masque_set`, a
#'   named list of per-table audit data.tables, printed table by table.
#'
#' @examples
#' r <- propose_roles(iris, detect = FALSE)
#' r$role[r$col == "Sepal.Length"] <- "outcome"
#' r$role[r$col == "Species"] <- "covariate"
#' m <- mask(iris, r, mode = "collaborate", seed = 1)
#' audit_mask(m)
#'
#' @seealso [mask()].
#' @export
audit_mask <- function(m, original = NULL, print = TRUE) {
  if (S7::S7_inherits(m, masque_set)) {
    return(.audit_mask_set(m, original, print))
  }
  if (!S7::S7_inherits(m, masque_obj)) {
    cli::cli_abort(
      paste0(
        "`m` must be a {.cls masque} or {.cls masque_set} object; got ",
        "{.cls {class(m)[1]}}."
      ),
      class = c("masque_bad_masque_obj_refusal", "orchestra_refusal")
    )
  }

  audit <- m@audit
  if (!is.null(original)) {
    audit <- .audit_recompute(original, m@synthetic, m@recipe, m@mode)
  } else if (is.null(audit)) {
    cli::cli_abort(c(
      paste0(
        "Audit is not stored on this masque object ",
        "(local mode does not auto-audit)."
      ),
      i = "Supply {.arg original} to recompute."
    ), class = c("masque_audit_missing_refusal", "orchestra_refusal"))
  } else {
    audit <- data.table::copy(audit)
  }

  if (isTRUE(print)) .print_audit(audit, m@mode)
  invisible(audit)
}

# Internal: audit_mask() for a masque_set; one audit per table, in set order.
.audit_mask_set <- function(m, original, print) {
  tables <- names(m@synthetic)
  audits <- m@audit
  if (is.null(audits) && is.null(original)) {
    cli::cli_abort(c(
      paste0(
        "Audits are not stored on this masque_set ",
        "(local mode does not auto-audit)."
      ),
      i = "Supply {.arg original} as a named list of the original tables."
    ), class = c("masque_audit_missing_refusal", "orchestra_refusal"))
  }
  if (!is.null(original)) {
    if (!is.list(original) || is.data.frame(original) ||
      is.null(names(original))) {
      cli::cli_abort(
        "`original` must be a named list of tables for a masque_set.",
        class = c("masque_bad_original_refusal", "orchestra_refusal")
      )
    }
    missing <- setdiff(tables, names(original))
    if (length(missing)) {
      cli::cli_abort(
        c(
          "`original` is missing table{?s}: {.val {missing}}.",
          i = "Set tables: {.val {tables}}."
        ),
        class = c("masque_bad_original_refusal", "orchestra_refusal")
      )
    }
    audits <- lapply(tables, function(nm) {
      linked <- unlist(lapply(m@recipe@links, function(lk) {
        if (nm %in% lk$tables) lk$name
      }), use.names = FALSE)
      .audit_recompute(
        original[[nm]], m@synthetic[[nm]], m@recipe@recipes[[nm]], m@mode,
        linked = as.character(linked)
      )
    })
    names(audits) <- tables
  } else {
    audits <- lapply(audits, data.table::copy)
  }

  if (isTRUE(print)) {
    for (nm in tables) .print_audit(audits[[nm]], m@mode, table = nm)
  }
  invisible(audits)
}

# Internal: recompute an audit from the caller's original, renamed as mask()
# cleaned it, against the clone under the names the recipe's roles use.
.audit_recompute <- function(original, synth, rec, mode,
                             linked = character()) {
  if (!is.data.frame(original)) {
    cli::cli_abort(
      "`original` must be a data frame; got {.cls {class(original)[1]}}.",
      class = c("masque_bad_original_refusal", "orchestra_refusal")
    )
  }
  original <- .apply_cleaning_forward(original, rec@cleaning)
  cmap <- rec@column_name_map
  if (!is.null(cmap) && length(cmap)) {
    inv <- stats::setNames(names(cmap), unlist(cmap, use.names = FALSE))
    nm <- names(synth)
    hits <- nm %in% names(inv)
    nm[hits] <- unname(inv[nm[hits]])
    synth <- data.table::copy(synth)
    data.table::setnames(synth, nm)
  }
  .compute_audit(original, synth, rec, mode, linked = linked)
}

.print_audit <- function(audit, mode, table = NULL) {
  cli::cli_h1(if (is.null(table)) {
    sprintf("masque audit (mode = %s)", mode)
  } else {
    sprintf("masque audit: table %s (mode = %s)", .cli_literal(table), mode)
  })

  n_high <- sum(audit$leakage_class == "high")
  n_med <- sum(audit$leakage_class == "medium")
  n_low <- sum(audit$leakage_class == "low")

  cli::cli_bullets(c(
    "*" = sprintf(
      "%d HIGH, %d medium, %d low across %d columns",
      n_high, n_med, n_low, nrow(audit)
    )
  ))

  if (!is.na(audit$na_pattern_uniqueness[1L])) {
    pct <- 100 * audit$na_pattern_uniqueness[1L]
    cli::cli_bullets(c(
      "*" = sprintf("Rows with a globally unique NA pattern: %.1f%%", pct)
    ))
  }

  for (cls in c("high", "medium", "low")) {
    rows <- audit[audit$leakage_class == cls, , drop = FALSE]
    if (!nrow(rows)) next
    cli::cli_h2(sprintf("%s (%d)", toupper(cls), nrow(rows)))
    for (i in seq_len(nrow(rows))) {
      line <- sprintf(
        "  %-9s %-32s  %s",
        rows$role[i], rows$col[i], rows$notes[i]
      )
      switch(cls,
        high   = cli::cli_alert_danger(.cli_literal(line)),
        medium = cli::cli_alert_warning(.cli_literal(line)),
        low    = cli::cli_alert_info(.cli_literal(line))
      )
    }
  }

  # Table-level checks: joint matches, rare crosses, then informational notes.
  joint <- attr(audit, "joint")
  if (!is.null(joint) && nrow(joint)) {
    cli::cli_h2("Table-level checks")
    for (i in seq_len(nrow(joint))) {
      line <- sprintf(
        "  %-9s %s",
        if (joint$leakage_class[i] == "info") "note" else
          toupper(joint$leakage_class[i]),
        joint$notes[i]
      )
      switch(joint$leakage_class[i],
        high   = cli::cli_alert_danger(.cli_literal(line)),
        medium = cli::cli_alert_warning(.cli_literal(line)),
        cli::cli_alert_info(.cli_literal(line))
      )
    }
  }
  invisible(NULL)
}
