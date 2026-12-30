#' Internal: build the audit data.table for a (df, synth, recipe, mode) tuple
#'
#' Called by `mask()` in `collaborate` mode and by `audit_mask()` on demand.
#' Returns a data.table with one row per column of the original data frame;
#' the table-level checks sit in its `"joint"` attribute.
#'
#' @keywords internal
#' @noRd
.compute_audit <- function(df, synth, rec, mode, linked = character()) {
  cols <- rec@roles$col
  has_action <- "action" %in% names(rec@roles)
  # Columns coarsened in place by the geomask. Retained, but displaced and
  # site-grouped, so they are not "kept as-is".
  coarsened <- unlist(lapply(rec@coords, function(cr) c(cr$lat, cr$lon)),
                      use.names = FALSE)
  if (is.null(coarsened)) coarsened <- character()
  na_pattern_uniq <- .global_na_pattern_uniqueness(df)
  strata <- .audit_strata(df, rec)
  design_cols <- intersect(
    rec@roles$col[rec@roles$role == "design"], names(df)
  )
  fixed_cols <- intersect(
    rec@roles$col[rec@roles$role %in% c("design", "treatment", "id")], names(df)
  )
  grain <- if (S7::prop_exists(rec, "grain")) rec@grain else list()
  unit_grain <- Filter(function(g) identical(g$synthesised, "unit"), grain)
  grained <- unlist(lapply(unit_grain, `[[`, "cols"), use.names = FALSE)
  row_grain <- Filter(function(g) identical(g$synthesised, "row"), grain)
  events <- .prop_or(rec, "events", list())
  allow_kept_outcome <- S7::prop_exists(rec, "allow_kept_outcome") &&
    isTRUE(rec@allow_kept_outcome)

  rows <- lapply(cols, function(col) {
    i <- which(rec@roles$col == col)
    role <- rec@roles$role[i]
    kind <- rec@roles$kind[i]
    action <- if (has_action) rec@roles$action[i] else NA_character_
    # A roles table without the flag is graded by name.
    pii <- isTRUE((rec@roles$pii_suspected %||% .is_pii_name(rec@roles$col))[i])

    in_synth <- col %in% names(synth)
    map <- rec@level_maps[[col]]
    if (is.numeric(df[[col]]) && !is.null(map)) map <- .exact_key_map(map)
    alias_status <- if (!in_synth) {
      "dropped"
    } else if (is.null(map)) {
      "passthrough"
    } else if (length(map) > 0L && all(unname(map) %in% names(map))) {
      # A permutation maps the vocabulary onto itself: the labels moved,
      # but every real label is still visible.
      "permuted"
    } else {
      "aliased"
    }

    n <- nrow(df)
    x <- df[[col]]
    two_valued <- kind %in% .numeric_kinds() &&
      length(unique(x[!is.na(x)])) == 2L
    # Grained and whole-valued numerics repeat real values by construction.
    is_grained <- col %in% grained
    by_excess <- in_synth && kind %in% .numeric_kinds() &&
      .audit_numeric_resimulated(action) &&
      (is_grained ||
        (role %in% c("covariate", "outcome") && .is_whole_valued(x)))
    grain_units <- NULL
    if (is_grained) {
      g <- Filter(function(g) col %in% g$cols, unit_grain)[[1L]]
      grain_units <- .unit_id(df, g$unit)
    }

    exact_match_pct <- NA_real_
    comparable_n <- NA_integer_
    if (in_synth && kind %in% c("numeric", "integer")) {
      y <- synth[[col]]
      comparable <- !is.na(x) & !is.na(y)
      comparable_n <- as.integer(sum(comparable))
      if (comparable_n > 0L) {
        matched <- comparable & (x == y)
        exact_match_pct <- 100 * sum(matched) / comparable_n
      }
    }

    # A re-simulated number that tracks the original at its own row.
    row_track <- list(all = NA_real_, within = NA_real_)
    if (in_synth && kind %in% c("numeric", "integer") &&
      .audit_numeric_resimulated(action) && !is_grained && !two_valued &&
      !(col %in% linked) && comparable_n >= .MIN_STRATUM) {
      row_track <- .row_tracking(
        x, synth[[col]], .audit_row_terms(df, rec, x)
      )
    }

    # Same-row match against a permutation baseline: categorical, date and
    # two-valued columns, compared in the original label space.
    same <- NULL
    if (in_synth && (two_valued || by_excess ||
      kind %in% c(.categorical_kinds(), .date_kinds()))) {
      groups <- if ((two_valued || by_excess) && !is_grained &&
        .audit_numeric_resimulated(action)) {
        strata
      }
      same <- .same_row_stats(
        x, synth[[col]], map,
        groups = groups,
        units = if (is_grained) {
          grain_units
        } else {
          .constant_unit(x, df, setdiff(design_cols, col))
        }
      )
    }
    value_set <- if (is_grained && is.null(map) && !two_valued &&
      is.numeric(x) && !.is_whole_valued(x)) {
      .unit_value_set(x, synth[[col]], grain_units)
    }

    n_unique_levels <- NA_integer_
    freq_min <- NA_integer_
    # A linked number is coded like a label.
    if (kind %in% c("factor", "character", "logical") || col %in% linked) {
      x_clean <- x[!is.na(x)]
      n_unique_levels <- length(unique(x_clean))
      # As text, so that a factor level without rows is not counted.
      tbl <- table(as.character(x_clean))
      freq_min <- if (length(tbl)) as.integer(min(tbl)) else NA_integer_
    }
    repeated_row <- in_synth && role == "covariate" && .shareable_mode(mode) &&
      isTRUE(freq_min > 1L) &&
      .label_repeats_one_row(df, col, intersect(cols, names(synth)), fixed_cols)

    na_pct <- 100 * sum(is.na(x)) / n

    few_units <- identical(action, "scramble") && any(vapply(
      grain, function(g) {
        col %in% g$cols && (.few_values(x) ||
          (g$n_observed %||% g$n_units) < .MIN_STRATUM)
      }, logical(1L)
    ))

    is_coarsened <- col %in% coarsened
    leakage_class <- .classify_leakage(
      role = role, kind = kind, action = action, pii = pii, mode = mode,
      in_synth = in_synth, alias_status = alias_status,
      exact_match_pct = exact_match_pct, freq_min = freq_min,
      n_unique_levels = n_unique_levels, n_rows = n,
      coarsened = is_coarsened,
      same_row_excess = if (is.null(same)) NA_real_ else same$excess,
      same_row_sd = if (is.null(same)) NA_real_ else same$sd,
      two_valued = two_valued, linked = col %in% linked,
      by_excess = by_excess, grained = is_grained,
      allow_kept_outcome = allow_kept_outcome,
      value_set_pct = if (is.null(value_set)) NA_real_ else value_set$pct,
      row_track = row_track, few_units = few_units,
      repeated_row = repeated_row
    )

    notes <- .audit_notes(
      role, kind, action, pii, alias_status, mode, leakage_class,
      exact_match_pct, freq_min, coarsened = is_coarsened,
      same = if (col %in% linked) NULL else same,
      two_valued = two_valued || by_excess,
      allow_kept_outcome = allow_kept_outcome,
      row_grain = Filter(function(g) col %in% g$cols, row_grain),
      few_units = few_units, repeated_row = repeated_row,
      value_set = value_set, linked = col %in% linked,
      event = if (col %in% unlist(lapply(events, `[[`, "status"))) {
        "status"
      } else if (col %in% unlist(lapply(events, `[[`, "time"))) {
        "time"
      }
    )
    tracked <- c(row_track$within, row_track$all)
    if (isTRUE(abs(row_track$within) >= .AUDIT_THRESHOLDS$row_cor_within_medium) ||
      isTRUE(abs(row_track$all) >= .AUDIT_THRESHOLDS$row_cor)) {
      notes <- sprintf(
        "tracks the original row by row (r = %.2f)",
        tracked[which(!is.na(tracked))[1L]]
      )
    }

    data.table::data.table(
      col                    = col,
      role                   = role,
      action                 = if (is.na(action)) "" else action,
      kind                   = kind,
      leakage_class          = leakage_class,
      n_unique_levels        = n_unique_levels,
      freq_min               = freq_min,
      exact_match_pct        = exact_match_pct,
      comparable_n           = comparable_n,
      na_pct                 = na_pct,
      na_pattern_uniqueness  = na_pattern_uniq,
      alias_status           = alias_status,
      notes                  = notes,
      same_row_pct           = if (is.null(same)) NA_real_ else same$observed,
      baseline_pct           = if (is.null(same)) NA_real_ else same$baseline,
      excess_pct             = if (is.null(same)) NA_real_ else same$excess
    )
  })

  audit <- data.table::rbindlist(rows)
  joint <- .joint_audit(df, synth, rec, mode, audit, linked, strata)
  data.table::setattr(audit, "joint", joint)
  audit
}

# Percentage points of rows (cells for rare crosses) and z of the chance null.
.AUDIT_THRESHOLDS <- list(
  same_row_medium = list(excess = 10, z = 4),
  same_row_high = list(excess = 50, z = 4),
  value_set_high = 50,
  # Tracking of a number on its own row: overall, and inside small levels. A real
  # alpha design conditioned on 24 genotypes of three rows reaches 0.81.
  row_cor = 0.95,
  row_cor_within_high = 0.9,
  row_cor_within_medium = 0.7,
  row_cell_small = 10L,
  joint_medium = list(excess = 5, z = 4),
  joint_high = list(excess = 20, z = 4),
  # Few different rows are possible when at least this percent of rows drawn
  # column by column, copying nobody, are real rows.
  few_rows = 50,
  rare_medium = list(excess = 1, z = 3),
  rare_high = list(excess = 3, z = 4)
)

# Permutations drawn for each table-level baseline, and the fixed seed they
# are drawn under (the caller's RNG state is restored afterwards).
.AUDIT_PERMUTATIONS <- 20L
.AUDIT_SEED <- 160L

# TRUE when an excess clears a threshold pair; NA never does.
.excess_clears <- function(excess, sd, rule) {
  isTRUE(is.finite(excess) && excess >= rule$excess &&
    excess >= rule$z * sd)
}

# The columns a clone's numbers were conditioned or shifted on, sorted into
# large terms, whose means a clone may keep, and the rows held by small levels,
# whose means sit close to those rows. A treatment's means are the point of a
# conditional clone, so its levels count as small only below the stratum floor.
# A level's size is the number of its rows that hold a value of `x`.
.audit_row_terms <- function(df, rec, x) {
  observed <- !is.na(x)
  used <- intersect(.prop_or(rec, "conditioning_used", character()), names(df))
  shifted <- .prop_or(rec, "conditioning_shifted", character())
  cols <- intersect(unique(c(used, unlist(strsplit(shifted, ":", fixed = TRUE)))), names(df))
  treatment <- rec@roles$col[rec@roles$role == "treatment"]
  small_rows <- rep(FALSE, nrow(df))
  large <- list()
  # Observed values per level, row by row, for a partition.
  level_size <- function(partition) {
    id <- .row_group_id(.cols(df, partition))
    tabulate(id[observed], max(id))[id]
  }
  for (cl in cols) {
    trt <- cl %in% treatment
    size <- level_size(cl)
    top <- if (trt) .MIN_STRATUM - 1L else .AUDIT_THRESHOLDS$row_cell_small
    bottom <- if (trt) 2L else 3L
    small_rows <- small_rows | (size >= bottom & size <= top)
    if (stats::median(size[observed]) > top) {
      large <- c(large, list(df[[cl]]))
    }
  }
  # A pair, as rep within site, is a term of its own: its cells can be small
  # when neither column's levels are.
  for (term in shifted[grepl(":", shifted, fixed = TRUE)]) {
    parts <- strsplit(term, ":", fixed = TRUE)[[1L]]
    if (!all(parts %in% names(df))) next
    size <- level_size(parts)
    small_rows <- small_rows |
      (size >= 3L & size <= .AUDIT_THRESHOLDS$row_cell_small)
    if (stats::median(size[observed]) > .AUDIT_THRESHOLDS$row_cell_small) {
      large <- c(large, list(.shift_term(df, term)))
    }
  }
  if (length(used) >= 2L) {
    size <- level_size(used)
    small_rows <- small_rows |
      (size >= .MIN_STRATUM & size <= .AUDIT_THRESHOLDS$row_cell_small)
  }
  list(large = large, small_rows = small_rows)
}

# Correlation of a number with its original overall and, on the rows of small
# levels, after the means of the large terms are taken out.
.row_tracking <- function(x, y, terms) {
  both <- is.finite(x) & is.finite(y)
  r <- function(a, b) {
    if (length(a) >= 2L && stats::sd(a) > 0 && stats::sd(b) > 0) stats::cor(a, b) else NA_real_
  }
  a <- as.numeric(x[both])
  b <- as.numeric(y[both])
  overall <- r(a, b)
  small <- terms$small_rows[both]
  if (sum(small) < .MIN_STRATUM) {
    return(list(all = overall, within = NA_real_))
  }
  for (g in terms$large) {
    g <- as.character(g[both])
    g[is.na(g)] <- ".na"
    a <- a - stats::ave(a, g)
    b <- b - stats::ave(b, g)
  }
  list(all = overall, within = r(a[small], b[small]))
}

# A scrambled numeric column is re-simulated through the copula, within the
# conditioning strata when the clone is conditional; a noise column is drawn
# independently and is checked the same way.
.audit_numeric_resimulated <- function(action) {
  is.na(action) || !nzchar(action) || action %in% c("scramble", "noise")
}

# Row strata of a conditional clone (an integer id per row), else NULL.
.audit_strata <- function(df, rec) {
  if (!isTRUE(rec@conditional)) {
    return(NULL)
  }
  used <- intersect(rec@conditioning_used, names(df))
  if (!length(used)) {
    return(NULL)
  }
  .row_group_id(.cols(df, used))
}

# Dense integer id of each row's combination of the columns in `cols` (a list
# or data frame); NA is a value like any other.
.row_group_id <- function(cols) {
  codes <- lapply(cols, function(x) match(x, unique(x)))
  data.table::frankv(codes, ties.method = "dense")
}

# TRUE when all rows of some label of `col` are one real row listed again. They
# are equal on every column in `kept`, those of the clone, and what they hold
# outside `col` and the `fixed` columns occurs under no other label. Without that
# second part, identical replicates or the plots of a site would count.
.label_repeats_one_row <- function(df, col, kept, fixed) {
  rest <- setdiff(kept, c(col, fixed))
  if (!length(rest)) {
    return(FALSE)
  }
  x <- as.character(df[[col]])
  label <- match(x, unique(x))
  if (max(label) < 2L) {
    return(FALSE)
  }
  # The number of different `b` beside each `a`, row by row.
  n_beside <- function(a, b) {
    pairs <- unique(data.table::data.table(a = a, b = b))
    tabulate(pairs$a, max(a))[a]
  }
  same_row <- n_beside(label, .row_group_id(.cols(df, union(kept, col)))) == 1L
  apart <- n_beside(.row_group_id(.cols(df, rest)), label) == 1L
  any(!is.na(x) & same_row & apart)
}

# For each row of `cand`, whether the same combination occurs in `ref`; both
# hold integer codes in the same columns.
.rows_found <- function(cand, ref) {
  n_ref <- nrow(ref)
  ids <- data.table::frankv(
    data.table::rbindlist(list(ref, cand)), ties.method = "dense"
  )
  ids[n_ref + seq_len(nrow(cand))] %in% ids[seq_len(n_ref)]
}

# Combinations held by exactly one row of `cand` and exactly one row of `ref`.
.singleton_overlap <- function(cand, ref) {
  n_ref <- nrow(ref)
  ids <- data.table::frankv(
    data.table::rbindlist(list(ref, cand)), ties.method = "dense"
  )
  k <- max(ids)
  in_ref <- tabulate(ids[seq_len(n_ref)], k)
  in_cand <- tabulate(ids[n_ref + seq_len(nrow(cand))], k)
  sum(in_cand == 1L & in_ref == 1L)
}

# Row ids of the coarsest replicated design unit within which `x` takes one
# value (its chance matches move unit by unit); NULL when there is none.
.constant_unit <- function(x, df, design_cols) {
  best <- NULL
  best_units <- Inf
  for (dc in design_cols) {
    u <- .row_group_id(list(df[[dc]]))
    n_units <- max(u)
    if (n_units >= best_units || n_units * 2L > length(x)) next
    distinct <- tapply(x, u, function(v) length(unique(v[!is.na(v)])))
    if (all(distinct <= 1L)) {
      best <- u
      best_units <- n_units
    }
  }
  best
}

# Same-row share, permutation chance share (within `groups`), excess and a
# binomial SD counted in `units`, for one clone column.
.same_row_stats <- function(x, y, map, groups = NULL, units = NULL) {
  x_cmp <- if (is.null(map)) .audit_values(x) else .level_key(x)
  y_cmp <- .audit_values(.audit_original_space(y, map))
  comparable <- !is.na(x_cmp) & !is.na(y)
  m <- sum(comparable)
  if (m == 0L) {
    return(NULL)
  }
  matched <- comparable & !is.na(y_cmp) & x_cmp == y_cmp
  observed <- 100 * sum(matched) / m

  # Chance share: sum over groups of n_gk^2 / n_g, over the comparable rows.
  g <- if (is.null(groups)) {
    rep(1L, m)
  } else {
    .row_group_id(list(groups[comparable]))
  }
  pair <- .row_group_id(list(g, x_cmp[comparable]))
  pair_n <- tabulate(pair)
  pair_group <- g[match(seq_along(pair_n), pair)]
  chance <- sum(pair_n^2 / tabulate(g)[pair_group]) / m

  m_eff <- if (is.null(units)) m else length(unique(units[comparable]))
  sd <- 100 * sqrt(chance * (1 - chance) / m_eff)
  list(
    observed = observed, baseline = 100 * chance,
    excess = observed - 100 * chance, sd = sd
  )
}

# Share of a grained column's clone unit values that are real unit values.
.unit_value_set <- function(x, y, units) {
  first <- function(v) {
    o <- which(!is.na(v))
    v[o[!duplicated(units[o])]]
  }
  real <- first(x)
  clone <- first(y)
  if (!length(clone)) {
    return(NULL)
  }
  hits <- sum(clone %in% real)
  list(pct = 100 * hits / length(clone), hits = hits, n = length(clone))
}

# Values comparable by equality: numbers stay numbers, the rest characters.
.audit_values <- function(x) {
  if (is.numeric(x) && !is.factor(x)) {
    return(as.numeric(x))
  }
  as.character(x)
}

# A clone column read back into the original label space through its map.
.audit_original_space <- function(y, map) {
  if (is.null(map)) {
    return(y)
  }
  inv <- stats::setNames(names(map), unname(map))
  .map_lookup(inv, .level_key(y))
}

# Table-level checks against permutation baselines. Design, treatment, id,
# aliased text and linked columns match by construction and are held fixed.
.joint_audit <- function(df, synth, rec, mode, audit, linked, strata) {
  collab <- .shareable_mode(mode)
  coarsened <- unlist(lapply(rec@coords, function(cr) c(cr$lat, cr$lon)),
                      use.names = FALSE)
  retained <- audit$alias_status != "dropped" & !(audit$col %in% coarsened)
  structural <- audit$role %in% c("design", "treatment", "id") |
    (audit$role == "text" & audit$action == "alias") |
    audit$col %in% linked
  fixed_cols <- audit$col[retained & structural]
  content_cols <- audit$col[retained & !structural]
  n <- nrow(df)
  out <- list()

  if (length(content_cols) && n > 0L) {
    codes <- .joint_codes(df, synth, rec, c(fixed_cols, content_cols))
    groups <- lapply(content_cols, function(col) {
      i <- match(col, audit$col)
      if (audit$kind[i] %in% .numeric_kinds() &&
        .audit_numeric_resimulated(audit$action[i])) {
        strata
      }
    })
    names(groups) <- content_cols
    st <- with_rng_state(
      .AUDIT_SEED,
      .joint_match_stats(
        codes$orig, codes$clone, content_cols, groups, fixed_cols
      )
    )
    # One row is the smallest step a share can take.
    st$sd <- pmax(st$sd, 100 / n)
    # Where few different rows are possible, a fresh sample repeats real rows
    # too.
    few_rows <- .excess_clears(
      st$observed[2L] - st$baseline[2L], st$sd[2L], .AUDIT_THRESHOLDS$joint_high
    ) && with_rng_state(
      .AUDIT_SEED, .fresh_row_share(codes$orig, content_cols)
    ) >= .AUDIT_THRESHOLDS$few_rows
    labels <- c(same_row_joint = "same-row joint match",
                whole_row = "whole-row match")
    for (k in seq_along(labels)) {
      out[[length(out) + 1L]] <- .joint_row(
        check = names(labels)[k],
        cols = if (k == 1L) content_cols else c(fixed_cols, content_cols),
        observed = st$observed[k], baseline = st$baseline[k],
        sd = st$sd[k], label = labels[[k]], unit = "%",
        high = .AUDIT_THRESHOLDS$joint_high,
        medium = .AUDIT_THRESHOLDS$joint_medium, collab = collab,
        few_rows = k == 2L && few_rows
      )
    }
  }

  visible <- audit$col[retained &
    audit$role %in% c("covariate", "outcome") &
    audit$kind %in% .categorical_kinds() &
    audit$alias_status %in% c("passthrough", "permuted")]
  if (length(visible) >= 2L && n > 0L) {
    rare <- with_rng_state(
      .AUDIT_SEED, .rare_cross_stats(df, synth, visible)
    )
    out[[length(out) + 1L]] <- .joint_row(
      check = "rare_cross", cols = visible,
      observed = rare$observed, baseline = rare$baseline,
      # Half a cell: the null of a rare count can have no spread at all.
      sd = max(rare$sd, 0.5),
      label = "clone singleton cells also unique in the original",
      unit = " cells",
      high = .AUDIT_THRESHOLDS$rare_high,
      medium = .AUDIT_THRESHOLDS$rare_medium, collab = collab
    )
  }

  # Labels cannot tell a trial from a rep restarted within it, so the note
  # names every top-level design column whose units differ in size.
  unequal <- .unequal_unit_cols(
    df, audit$col[retained & audit$role == "design"]
  )
  if (length(unequal)) {
    out[[length(out) + 1L]] <- data.table::data.table(
      check = "unit_sizes", cols = paste(unequal, collapse = ", "),
      observed = NA_real_, baseline = NA_real_, excess = NA_real_,
      sd = NA_real_, leakage_class = "info",
      notes = sprintf(
        paste0(
          "unit sizes differ across %s; the multiset of sizes can link the ",
          "clone to a public trial list"
        ),
        paste(unequal, collapse = ", ")
      )
    )
  }

  if (!length(out)) {
    return(.joint_row_template()[0L])
  }
  data.table::rbindlist(out)
}

.joint_row_template <- function() {
  data.table::data.table(
    check = character(), cols = character(), observed = numeric(),
    baseline = numeric(), excess = numeric(), sd = numeric(),
    leakage_class = character(), notes = character()
  )
}

# One graded table-level row. Local mode reports the verdict in the notes but
# grades it low. `few_rows` holds a high verdict to medium.
.joint_row <- function(check, cols, observed, baseline, sd, label, unit,
                       high, medium, collab, few_rows = FALSE) {
  excess <- observed - baseline
  verdict <- if (.excess_clears(excess, sd, high)) {
    "high"
  } else if (.excess_clears(excess, sd, medium)) {
    "medium"
  } else {
    "low"
  }
  fmt <- if (unit == "%") "%.1f%%" else paste0("%.1f", unit)
  notes <- sprintf(
    paste0("%s ", fmt, " vs chance ", fmt, " (sd %.1f)"),
    label, observed, baseline, sd
  )
  if (few_rows && verdict == "high") {
    verdict <- "medium"
    notes <- paste0(notes, "; few different rows are possible")
  }
  if (!collab && verdict != "low") {
    notes <- sprintf(
      "%s; %s when shared (null or collaborate mode)", notes, toupper(verdict)
    )
  }
  data.table::data.table(
    check = check, cols = paste(cols, collapse = ", "),
    observed = observed, baseline = baseline, excess = excess, sd = sd,
    leakage_class = if (collab) verdict else "low", notes = notes
  )
}

# Integer codes of the original and the clone on a shared code space, the
# clone read back into the original labels; NA is a code of its own.
.joint_codes <- function(df, synth, rec, cols) {
  orig <- vector("list", length(cols))
  clone <- vector("list", length(cols))
  for (j in seq_along(cols)) {
    map <- rec@level_maps[[cols[j]]]
    if (is.numeric(df[[cols[j]]]) && !is.null(map)) map <- .exact_key_map(map)
    x <- if (is.null(map)) .audit_values(df[[cols[j]]]) else
      .level_key(df[[cols[j]]])
    y <- .audit_values(.audit_original_space(synth[[cols[j]]], map))
    if (is.null(map) && is.numeric(x) && is.numeric(y)) {
      y <- .undo_jitter(y, x)
    }
    if (is.character(x) != is.character(y)) {
      x <- as.character(x)
      y <- as.character(y)
    }
    u <- unique(c(x, y))
    orig[[j]] <- match(x, u)
    clone[[j]] <- match(y, u)
  }
  names(orig) <- names(clone) <- cols
  list(
    orig = data.table::as.data.table(orig),
    clone = data.table::as.data.table(clone)
  )
}

# Clone numbers `y` within half a measurement step of a value of `x`, read as
# that value: the jitter of a collaborate clone moves them no further. Whole
# numbers are rounded after the jitter and are left as they are.
.undo_jitter <- function(y, x) {
  step <- .detect_resolution(x[is.finite(x)])
  ok <- which(is.finite(y))
  if (step <= 0 || .is_whole_valued(x) || !length(ok)) {
    return(y)
  }
  ref <- sort(unique(x[is.finite(x)]))
  middle <- (ref[-1L] + ref[-length(ref)]) / 2
  near <- ref[findInterval(y[ok], middle) + 1L]
  # The tolerance covers rounding in the last digits.
  hit <- abs(near - y[ok]) <= step / 2 * (1 + 1e-6)
  y[ok[hit]] <- near[hit]
  y
}

# Shares (percent of rows) of the clone and of clones whose content columns are
# independent permutations of the original: rows that match their own original
# row, and rows found anywhere in it.
.joint_match_stats <- function(orig, clone, content, groups, fixed) {
  n <- nrow(orig)
  same_row <- function(cand) {
    ok <- rep(TRUE, n)
    for (col in content) ok <- ok & cand[[col]] == orig[[col]]
    mean(ok)
  }
  # Fixed columns that identify every row leave a clone row one candidate,
  # its own original row: the whole-row share is then the same-row share.
  unique_key <- length(fixed) > 0L &&
    anyDuplicated(.row_group_id(lapply(fixed, function(f) orig[[f]]))) == 0L
  whole_row <- function(cand) {
    same_fixed <- all(vapply(fixed, function(f) {
      identical(cand[[f]], orig[[f]])
    }, logical(1L)))
    if (unique_key && same_fixed) {
      return(same_row(cand))
    }
    mean(.rows_found(cand, orig))
  }
  shares <- function(cand) c(same_row(cand), whole_row(cand))
  observed <- shares(clone)
  draws <- vapply(seq_len(.AUDIT_PERMUTATIONS), function(b) {
    cand <- data.table::copy(orig)
    for (col in content) {
      data.table::set(
        cand, j = col,
        value = orig[[col]][.permute_rows(n, groups[[col]])]
      )
    }
    shares(cand)
  }, numeric(2L))
  list(
    observed = 100 * observed,
    baseline = 100 * rowMeans(draws),
    sd = 100 * apply(draws, 1L, stats::sd)
  )
}

# Percent of rows that are real rows when each content column is permuted on its
# own over the whole table, so that no row is copied. A value held by only one
# different real row counts as a miss: it stands for one record, however often
# that record is repeated.
.fresh_row_share <- function(orig, content) {
  n <- nrow(orig)
  rows <- unique(orig)
  lone <- lapply(content, function(col) {
    tabulate(rows[[col]], max(orig[[col]]))[orig[[col]]] == 1L
  })
  names(lone) <- content
  hits <- vapply(seq_len(.AUDIT_PERMUTATIONS), function(b) {
    cand <- data.table::copy(orig)
    miss <- logical(n)
    for (col in content) {
      idx <- .permute_rows(n)
      data.table::set(cand, j = col, value = orig[[col]][idx])
      miss <- miss | lone[[col]][idx]
    }
    mean(!miss & .rows_found(cand, orig))
  }, numeric(1L))
  100 * mean(hits)
}

# A random row order, within `groups` when given.
.permute_rows <- function(n, groups = NULL) {
  idx <- seq_len(n)
  if (is.null(groups)) {
    return(idx[sample.int(n)])
  }
  as.integer(stats::ave(idx, groups, FUN = function(g) {
    g[sample.int(length(g))]
  }))
}

# Clone singleton cells of the visible labels that are also singletons in the
# original, for the clone and for independent permutations of the columns.
.rare_cross_stats <- function(df, synth, cols) {
  orig <- vector("list", length(cols))
  clone <- vector("list", length(cols))
  for (j in seq_along(cols)) {
    x <- as.character(df[[cols[j]]])
    y <- as.character(synth[[cols[j]]])
    u <- unique(c(x, y))
    orig[[j]] <- match(x, u)
    clone[[j]] <- match(y, u)
  }
  names(orig) <- names(clone) <- sprintf("v%d", seq_along(cols))
  orig <- data.table::as.data.table(orig)
  clone <- data.table::as.data.table(clone)
  overlap <- function(cand) .singleton_overlap(cand, orig)
  n <- nrow(orig)
  draws <- vapply(seq_len(.AUDIT_PERMUTATIONS), function(b) {
    cand <- data.table::copy(orig)
    for (col in names(cand)) {
      data.table::set(cand, j = col, value = orig[[col]][sample.int(n)])
    }
    as.numeric(overlap(cand))
  }, numeric(1L))
  list(
    observed = as.numeric(overlap(clone)),
    baseline = mean(draws), sd = stats::sd(draws)
  )
}

# Retained design columns, not nested in another, whose units differ in size.
.unequal_unit_cols <- function(df, design_cols) {
  ids <- lapply(design_cols, function(dc) .row_group_id(list(df[[dc]])))
  names(ids) <- design_cols
  out <- character()
  for (dc in design_cols) {
    sizes <- tabulate(ids[[dc]])
    if (length(sizes) < 2L || length(unique(sizes)) == 1L) next
    nested <- vapply(setdiff(design_cols, dc), function(other) {
      length(unique(ids[[other]])) < length(sizes) &&
        all(tapply(ids[[other]], ids[[dc]], function(v) {
          length(unique(v))
        }) == 1L)
    }, logical(1L))
    if (!any(nested)) out <- c(out, dc)
  }
  out
}

# Share of rows whose NA pattern no other row shares, grouped on the NA matrix.
.global_na_pattern_uniqueness <- function(df) {
  n <- nrow(df)
  if (n == 0L) {
    return(NA_real_)
  }
  if (ncol(df) == 0L) {
    return(if (n == 1L) 1 else 0)
  }
  pattern <- data.table::frankv(lapply(df, is.na), ties.method = "dense")
  sum(tabulate(pattern) == 1L) / n
}

.classify_leakage <- function(
  role, kind, action = NA_character_, pii, mode, in_synth, alias_status,
  exact_match_pct, freq_min, n_unique_levels, n_rows, coarsened = FALSE,
  same_row_excess = NA_real_, same_row_sd = NA_real_, two_valued = FALSE,
  linked = FALSE, by_excess = FALSE, grained = FALSE,
  allow_kept_outcome = FALSE, value_set_pct = NA_real_,
  row_track = list(all = NA_real_, within = NA_real_), few_units = FALSE,
  repeated_row = FALSE
) {
  # `collab` covers null mode too: both clones are meant to leave the owner,
  # so "collaborate" in the rules below means either.
  collab <- .shareable_mode(mode)

  # 0. A coordinate jittered in place is retained but displaced: MEDIUM.
  if (isTRUE(coarsened) && in_synth) {
    return(if (collab) "medium" else "low")
  }

  # 1. PII retained in the synthetic, even aliased: HIGH across the trust
  #    boundary, MEDIUM when the synthetic stays with the owner.
  if (pii && in_synth) {
    return(if (collab) "high" else "medium")
  }

  # 0b. A re-simulated number that tracks the original inside small conditioning
  #     cells, whose means are close to the rows themselves: HIGH.
  if (collab && isTRUE(abs(row_track$within) >= .AUDIT_THRESHOLDS$row_cor_within_high)) {
    return("high")
  }

  # 1b. Outcome kept as real values beside re-simulated columns in
  #     collaborate: HIGH, MEDIUM under `allow_kept_outcome = TRUE`.
  if (role == "outcome" && collab && in_synth && !is.na(action) &&
    action == "keep") {
    return(if (isTRUE(allow_kept_outcome)) "medium" else "high")
  }

  # 2. Treatment vocabulary visible in collaborate: HIGH. Both a plain
  #    pass-through and a label permutation expose every real label.
  if (role == "treatment" && collab &&
    alias_status %in% c("passthrough", "permuted")) {
    return("high")
  }

  # 3. Categorical or linked covariate with a frequency-1 level in collaborate,
  #    or a level whose rows are all one real row listed again: HIGH. A linked column is coded in place whatever its action.
  if (role == "covariate" && in_synth &&
    (kind %in% c("factor", "character", "logical") || isTRUE(linked)) &&
    collab && (isTRUE(freq_min == 1L) || isTRUE(repeated_row)) &&
    (isTRUE(linked) || !identical(action, "noise"))) {
    return("high")
  }

  # 3b. Excess-graded column far above chance, or real unit values: HIGH.
  if (collab && in_synth && (isTRUE(by_excess) || isTRUE(grained)) &&
    !isTRUE(linked) &&
    !(role %in% c("design", "treatment", "id")) &&
    (.excess_clears(
      same_row_excess, same_row_sd, .AUDIT_THRESHOLDS$same_row_high
    ) || isTRUE(value_set_pct >= .AUDIT_THRESHOLDS$value_set_high))) {
    return("high")
  }

  # 3c. Weaker tracking inside small levels, or overall only, where the clone may
  #     be keeping big environment means.
  if (collab && (isTRUE(abs(row_track$within) >= .AUDIT_THRESHOLDS$row_cor_within_medium) ||
    isTRUE(abs(row_track$all) >= .AUDIT_THRESHOLDS$row_cor))) {
    return("medium")
  }

  # 4. Outcome with exact-match-pct > 1% in collaborate: MEDIUM. Two-valued
  #    columns match by chance about half the time; rule 5b grades them.
  if (role == "outcome" && collab && !isTRUE(two_valued) &&
    !isTRUE(by_excess) && !is.na(exact_match_pct) && exact_match_pct > 1) {
    return("medium")
  }

  # 5. Numeric covariate with exact-match-pct > 5% in collaborate: MEDIUM
  if (role == "covariate" && kind %in% c("numeric", "integer") &&
    collab && !isTRUE(two_valued) && !isTRUE(by_excess) &&
    !is.na(exact_match_pct) && exact_match_pct > 5) {
    return("medium")
  }

  # 5b. Content column returned to its own row beyond chance in collaborate:
  #     MEDIUM. Structural and linked columns match by construction.
  if (collab && in_synth && !isTRUE(linked) &&
    !(role %in% c("design", "treatment", "id")) &&
    .excess_clears(
      same_row_excess, same_row_sd, .AUDIT_THRESHOLDS$same_row_medium
    )) {
    return("medium")
  }

  # 5c. A covariate or outcome coded in place because `links` names it keeps its
  #     pattern over the rows: MEDIUM, since the owner asked for it.
  if (collab && in_synth && isTRUE(linked) && role %in% c("covariate", "outcome")) {
    return("medium")
  }

  # 5d. Free text whose rows are only shuffled: MEDIUM, as when it is kept.
  if (role == "text" && collab && alias_status == "passthrough") {
    return("medium")
  }

  # 5e. Fewer than five unit values, each shown on many rows: each can be read
  #     from the clone. MEDIUM, since three or four sites is an ordinary series.
  if (collab && isTRUE(few_units)) {
    return("medium")
  }

  # 6. Non-design column kept as-is in collaborate mode: MEDIUM. Design
  #    columns are exempt, since keeping them is the point of the package.
  if (collab && !is.na(action) && action == "keep" && role != "design" &&
    in_synth) {
    return("medium")
  }

  "low"
}

.audit_notes <- function(role, kind, action, pii, alias_status, mode,
                         leakage_class, exact_match_pct, freq_min,
                         coarsened = FALSE, same = NULL, two_valued = FALSE,
                         allow_kept_outcome = FALSE, row_grain = list(),
                         few_units = FALSE, repeated_row = FALSE,
                         value_set = NULL, linked = FALSE, event = NULL) {
  collab <- .shareable_mode(mode)
  bits <- character()
  if (pii && !isTRUE(coarsened)) bits <- c(bits, "PII-pattern column name")
  if (isTRUE(coarsened)) {
    bits <- c(bits, "coordinate coarsened in place by the geomask")
  }
  if (alias_status == "aliased") bits <- c(bits, "levels aliased")
  if (isTRUE(linked) && collab && role %in% c("covariate", "outcome")) {
    bits <- c(bits, "linked: its codes keep its pattern over the rows")
  }
  if (alias_status == "permuted") {
    bits <- c(bits, "labels permuted; vocabulary visible")
  }
  if (alias_status == "dropped") bits <- c(bits, "dropped")
  if (alias_status == "passthrough" && !is.na(action) && action == "keep" &&
    role != "design" && collab && !isTRUE(coarsened)) {
    bits <- c(bits, "kept as-is - visible to collaborators")
    if (role == "outcome") {
      bits <- c(bits, if (isTRUE(allow_kept_outcome)) {
        "real outcome values allowed by allow_kept_outcome = TRUE"
      } else {
        paste0(
          "real outcome values; scramble or drop it, or pass ",
          "allow_kept_outcome = TRUE"
        )
      })
    }
  }
  if (role == "text" && collab && alias_status == "passthrough" &&
    !identical(action, "keep")) {
    bits <- c(bits, "rows shuffled; every real string is visible")
  }
  for (g in row_grain) {
    bits <- c(bits, sprintf(
      paste0(
        "constant within %s but synthesised row by row (%s); the clone ",
        "does not keep that grain"
      ),
      paste(g$unit, collapse = ":"), g$reason
    ))
  }
  if (few_units) bits <- c(bits, "its few real values can be read from the clone")
  if (alias_status == "passthrough" &&
    (role == "date" || kind %in% c("date", "datetime")) &&
    (is.na(action) || action == "scramble")) {
    bits <- c(bits, "date/time row-permuted")
  }
  if (identical(action, "noise") && !isTRUE(linked)) {
    bits <- c(bits, switch(event %||% "none",
      status = "linked event: real status patterns, moved between rows",
      time = "linked event: sum of gaps, each drawn on its own (noise)",
      none = "independent draws (noise)"
    ))
  }
  if (alias_status == "passthrough" && role == "treatment" && collab) {
    bits <- c(bits, "treatment passthrough in a clone meant to be shared (unexpected)")
  }
  if ((isTRUE(freq_min == 1L) || isTRUE(repeated_row)) &&
    role == "covariate" && collab && alias_status != "dropped" &&
    (isTRUE(linked) || !identical(action, "noise"))) {
    bits <- c(bits, if (isTRUE(repeated_row)) {
      "rare level (one real row, listed more than once)"
    } else {
      "rare level (freq = 1)"
    })
  }
  if (!is.na(exact_match_pct) && exact_match_pct > 1 && collab &&
    !isTRUE(two_valued)) {
    bits <- c(bits, sprintf("exact-match %.1f%%", exact_match_pct))
  }
  if (!is.null(same) && !(role %in% c("design", "treatment", "id")) &&
    isTRUE(same$excess >= .AUDIT_THRESHOLDS$same_row_medium$excess)) {
    bits <- c(bits, sprintf(
      "same-row %.1f%% vs chance %.1f%%", same$observed, same$baseline
    ))
  }
  if (!is.null(value_set) && collab &&
    value_set$pct >= .AUDIT_THRESHOLDS$value_set_high) {
    bits <- c(bits, sprintf(
      "%d of %d unit values are real values", value_set$hits, value_set$n
    ))
  }
  if (length(bits) == 0L) bits <- "ok"
  paste(bits, collapse = "; ")
}
