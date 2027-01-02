#' Internal: refuse to emit an unmasked coordinate
#'
#' A masked table must not carry a real coordinate. Coordinates are among the
#' most re-identifying columns a table holds -- a paddock position is close to
#' an identity -- so the burden is on the caller to say what should happen to
#' them, and the default when nothing is said is to stop.
#'
#' Two confidence tiers, because the cost of being wrong differs:
#'
#' - A column whose **name** says coordinate (`gps`, `lat`, `lon`, ...) is
#'   high confidence. Kept, undeclared and unaliased, it aborts.
#' - A column detected only by the **shape of its values** -- a numeric pair
#'   inside plausible latitude / longitude ranges, carrying real decimal
#'   precision -- is lower confidence and only warns, since a false positive
#'   would otherwise block a legitimate mask.
#'
#' Either way the caller can state otherwise, three ways: declare the pair to
#' `coords` so it is coarsened, give the column the action `drop`, or pass
#' `allow_unmasked_coords = TRUE` deliberately. mask_set() has neither argument,
#' so a set (`in_set`) is told to drop the column.
#'
#' @keywords internal
#' @noRd
.guard_unmasked_coords <- function(df, roles, coord_cols, allow,
                                   in_set = FALSE) {
  if (!"action" %in% names(roles)) {
    return(invisible(NULL))
  }
  kept <- roles$col[roles$action == "keep"]
  kept <- setdiff(kept, coord_cols) # declared to `coords`: already coarsened
  if (!length(kept)) {
    return(invisible(NULL))
  }

  named <- kept[.is_coord_name(kept)]
  shaped <- setdiff(.coordinate_shaped_pairs(df, kept), named)

  if (length(named) && in_set) {
    cli::cli_abort(c(
      paste0(
        "{cli::qty(length(named))}Coordinate column{?s} {.field {named}} ",
        "would be written unmasked."
      ),
      i = paste0(
        "Remove {cli::qty(length(named))}{?it/them} in the roles of that ",
        "table: {.code set_role(roles, \"{named[1]}\", action = \"drop\")}."
      ),
      i = paste0(
        "{.fn mask_set} cannot coarsen a position. {.fn mask} can, with ",
        "{.arg coords}, for a table masked on its own. That clone does not ",
        "join the set."
      )
    ), class = "masque_unmasked_coords")
  }

  if (length(named) && !isTRUE(allow)) {
    # `coords` refuses these: map coordinates by name, or beyond any degree.
    projected <- named[grepl("easting|northing|utm", named, ignore.case = TRUE) |
      vapply(named, function(cn) {
        is.numeric(df[[cn]]) && any(abs(df[[cn]]) > 180, na.rm = TRUE)
      }, logical(1L))]
    degrees <- setdiff(named, projected)
    cli::cli_abort(c(
      paste0(
        "{cli::qty(length(named))}Coordinate column{?s} {.field {named}} ",
        "would be written unmasked."
      ),
      x = paste0(
        "A real coordinate in a masked table is a re-identifying value: a ",
        "position locates the site, and often the operator with it."
      ),
      i = if (length(degrees)) paste0(
        "{cli::qty(length(degrees))}Coarsen {?it/them}: ",
        "{.code mask(df, roles, coords = list(c(lat = ",
        "\"...\", lon = \"...\")))}."
      ),
      i = if (length(projected)) paste0(
        "To coarsen {.field {projected}}, first convert the position to ",
        "latitude and longitude in decimal degrees. {.arg coords} takes no ",
        "other unit."
      ),
      i = paste0(
        "Or remove: ",
        "{.code set_role(roles, \"{named[1]}\", action = \"drop\")}."
      ),
      i = paste0(
        "Or, having decided the coordinate is not sensitive, say so: ",
        "{.code allow_unmasked_coords = TRUE}."
      )
    ), class = "masque_unmasked_coords")
  }

  if (length(named) && isTRUE(allow)) {
    cli::cli_warn(c(
      paste0(
        "{cli::qty(length(named))}Writing coordinate column{?s} ",
        "{.field {named}} unmasked, as instructed."
      ),
      i = paste0(
        "{.code allow_unmasked_coords = TRUE} was passed; recorded on the ",
        "recipe."
      )
    ), class = "masque_unmasked_coords_allowed")
  }

  if (length(shaped) && !isTRUE(allow)) {
    cli::cli_warn(c(
      paste0(
        "{cli::qty(length(shaped))}Column{?s} {.field {shaped}} ",
        "hold{?s/} values ",
        "shaped like geographic coordinates and {?is/are} being kept unmasked."
      ),
      i = paste0(
        "Detected from the values, not the name, so this may be a false ",
        "alarm. If {cli::qty(length(shaped))}{?it is/they are} coordinates, ",
        if (!in_set) "declare {?it/them} to {.arg coords} or ",
        "give {?it/them} the action {.val drop}."
      )
    ), class = "masque_coords_suspected")
  }
  invisible(NULL)
}

# Numeric columns that look like a coordinate pair by value: two or more
# non-integer columns in range for their axis, with four or more decimals.
.coordinate_shaped_pairs <- function(df, cols) {
  cand <- character()
  for (cn in cols) {
    x <- df[[cn]]
    if (!is.numeric(x)) next
    v <- x[is.finite(x)]
    if (length(v) < 3L || length(unique(v)) < 3L) next
    if (all(v == round(v))) next            # whole numbers: not a position
    if (max(abs(v)) > 180) next                      # outside any axis
    if (max(abs(v)) < 1) next                        # proportions, indices
    if (!.has_decimal_precision(v, 4L)) next         # metre-scale precision
    cand <- c(cand, cn)
  }
  if (length(cand) < 2L) character() else cand
}

# TRUE when some value needs at least `k` decimal places. The tolerance is
# relative, since 18.3 * 1000 is not exactly 18300 in double precision.
.has_decimal_precision <- function(v, k) {
  z <- v * 10^(k - 1L)
  any(abs(z - round(z)) > 1e-6 * pmax(1, abs(z)))
}
