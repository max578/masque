# Evaluate `expr` without the warning that a detected role was not applied, for
# tests that state the roles themselves or whose subject is something else.
quiet_detection <- function(expr) {
  suppressWarnings(expr, classes = "masque_detected_role_not_applied")
}
