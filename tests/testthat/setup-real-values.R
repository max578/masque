# Nearly every collaborate clone raises `masque_real_values`. These wrappers hold
# that one class back, so that any other warning in a test still shows.
# test-fix0181-real-values.R calls the package's own functions.
quiet_real_values <- function(fn) {
  force(fn)
  function(...) suppressWarnings(fn(...), classes = "masque_real_values")
}
mask <- quiet_real_values(masque::mask)
mask_set <- quiet_real_values(masque::mask_set)
masque <- quiet_real_values(masque::masque)
