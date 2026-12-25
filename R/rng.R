#' Run an expression under a temporary RNG state
#'
#' Wraps `withr::with_seed()` / `withr::with_preserve_seed()` so that
#' `mask()` and friends never mutate the caller's `.Random.seed`. Used as
#' the only stochastic-call boundary inside the package.
#'
#' @param seed Single integer, a key from `.fresh_key()`, or `NULL`. When
#'   `NULL`, the current RNG state is preserved (stochasticity happens, but
#'   `.Random.seed` is restored after `expr` returns). When numeric, the seed is
#'   set for the duration of `expr`. Under a key the generator starts from a
#'   state expanded from the key, and `.draw_perm()` draws from a subkey.
#' @param expr Expression to evaluate.
#'
#' @return The value of `expr`.
#' @keywords internal
#' @noRd
with_rng_state <- function(seed, expr) {
  if (is.null(seed)) {
    return(withr::with_preserve_seed(expr))
  }
  held <- .stream$perm
  on.exit(.stream$perm <- held)
  if (.is_key(seed)) {
    withr::local_preserve_seed()
    .stream$perm <- .keyed_draw(.sub_key(seed, "perm"), "perm")
    assign(".Random.seed", .key_state(seed), envir = globalenv())
    return(force(expr))
  }
  .check_seed(seed)
  .stream$perm <- NULL
  withr::with_seed(as.integer(seed), expr)
}

# The permutation draw of the keyed run in progress; NULL outside one.
.stream <- new.env(parent = emptyenv())
.stream$perm <- NULL

# One random permutation of 1:n, for alias maps and row permutations. Under a
# key it does not come from the generator: the clone shows enough of the
# numeric draws to solve for the generator's state, and with it every later draw.
.draw_perm <- function(n) {
  if (is.null(.stream$perm)) sample.int(n) else .stream$perm(n)
}

# Keys ------------------------------------------------------------------------

# A key is 256 bits written as 64 hexadecimal digits.
.is_key <- function(x) {
  is.character(x) && length(x) == 1L && grepl("^[0-9a-f]{64}$", x)
}

# A new key from the operating system. Without a system source the key still
# differs from call to call, but it can be guessed, so the call warns.
.fresh_key <- function() {
  key <- .new_owner_key()
  if (length(key)) {
    return(key)
  }
  warning(warningCondition(
    paste0(
      "No system random source was found, so the key of this clone comes from ",
      "the time and the process and could be guessed. Install openssl."
    ),
    class = "masque_weak_key"
  ))
  .sub_key(
    paste(format(Sys.time(), "%Y-%m-%d %H:%M:%OS6"), Sys.getpid(), tempfile()),
    "fallback"
  )
}

# The key of one consumer: a digest, so it does not lead back to `key`.
.sub_key <- function(key, label) {
  digest::digest(paste(key, label, sep = "\r"), algo = "sha256", serialize = FALSE)
}

# A Mersenne Twister state filled from the key: 10403 is that generator with
# inversion and rejection sampling, 624 marks the words as unused.
.key_state <- function(key) {
  h <- digest::getVDigest("sha256")(
    paste(key, "state", seq_len(78L), sep = "\r"), serialize = FALSE
  )
  at <- seq.int(1L, 63L, by = 2L)
  hex <- substring(rep(h, each = 32L), at, at + 1L)
  c(10403L, 624L, readBin(as.raw(strtoi(hex, 16L)), "integer", 624L, size = 4L))
}

# What a caller's `seed` stands for: an integer, a recipe's key, or a new key.
.resolve_seed <- function(seed) {
  if (is.null(seed)) {
    return(.fresh_key())
  }
  if (.is_key(seed)) {
    return(seed)
  }
  as.integer(.check_seed(seed))
}

# A seed is a whole, finite number within the integer range; set.seed()
# would truncate 1.5 to 1 and reject 2^31 with a bare error.
.check_seed <- function(seed) {
  ok <- is.numeric(seed) && length(seed) == 1L && !is.na(seed) &&
    is.finite(seed) && seed == round(seed) &&
    abs(seed) <= .Machine$integer.max
  if (ok) {
    return(invisible(seed))
  }
  got <- if (is.numeric(seed) && length(seed) == 1L) {
    format(seed, digits = 15L)
  } else {
    sprintf("<%s> of length %d", class(seed)[1L], length(seed))
  }
  cli::cli_abort(
    c(
      paste0(
        "`seed` must be a single integer (or NULL): a whole, finite number ",
        "within the integer range."
      ),
      x = "Got {got}.",
      i = "To repeat an unseeded clone, pass the key its recipe holds."
    ),
    class = c("masque_bad_seed_refusal", "orchestra_refusal")
  )
}

# `n` seeds drawn from the stream of `seed`, one per independent consumer.
.sub_seeds <- function(seed, n) {
  with_rng_state(seed, sample.int(.Machine$integer.max, n))
}

# One seed per table of a set, of the same kind as `seed`.
.table_seeds <- function(seed, table_names) {
  if (.is_key(seed)) {
    return(vapply(
      paste("table", table_names), .sub_key, character(1L),
      key = seed, USE.NAMES = FALSE
    ))
  }
  .sub_seeds(seed, length(table_names))
}

# Offset that roots the link-map stream away from the tables' own stream.
.LINK_SALT <- 104729L

# Seed of mask_set()'s link maps, distinct from the seed each table uses.
.link_seed <- function(seed) {
  if (.is_key(seed)) {
    return(.sub_key(seed, "links"))
  }
  .check_seed(seed)
  root <- (as.numeric(seed) + .LINK_SALT) %% .Machine$integer.max
  .sub_seeds(root, 1L)
}

# Offset that gives null mode its own stream, so a null clone and a local or
# collaborate clone under one seed draw from different streams.
.NULL_SALT <- 7919L

# Seed of a null-mode clone.
.null_seed <- function(seed) {
  if (.is_key(seed)) {
    return(.sub_key(seed, "null"))
  }
  .check_seed(seed)
  root <- (as.numeric(seed) + .NULL_SALT) %% .Machine$integer.max
  .sub_seeds(root, 1L)
}
