# A data.table that shares no column memory with its input, so a `:=` edit
# on a returned table never reaches the caller's data or the masque object.
.as_owned_dt <- function(x) {
  if (data.table::is.data.table(x)) {
    data.table::copy(x)
  } else {
    data.table::as.data.table(x)
  }
}

# Attributes a clone column carries: the ones its storage class is read by.
.COLUMN_ATTRIBUTES <- c("class", "levels", "tzone", "units")

# A column with its class, levels, time zone and units and no other attribute.
# The slots of an S4 column are attributes too, and part of its value.
.bare_column <- function(x) {
  at <- attributes(x)
  if (isS4(x)) {
    for (a in setdiff(names(at), c(.COLUMN_ATTRIBUTES, methods::slotNames(x)))) {
      attr(x, a) <- NULL
    }
    return(x)
  }
  attributes(x) <- at[names(at) %in% .COLUMN_ATTRIBUTES]
  x
}

# A new data.table holding the columns of `x` and nothing else of it: no key,
# index or table attribute, and bare columns that share no memory with `x`.
.bare_table <- function(x) {
  cols <- lapply(.as_owned_dt(x), .bare_column)
  data.table::setDT(cols)
  cols
}

# Column subset of a data.frame or data.table that keeps its class.
.cols <- function(x, j) {
  if (data.table::is.data.table(x)) {
    x[, j, with = FALSE]
  } else {
    x[, j, drop = FALSE]
  }
}
