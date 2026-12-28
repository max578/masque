# Evaluate `expr`, muffling its messages and warnings. Returns the value, the
# warning classes and texts, and the error (NULL when there is none).
caught <- function(expr) {
  classes <- texts <- character()
  err <- NULL
  value <- tryCatch(
    withCallingHandlers(
      expr,
      warning = function(w) {
        classes <<- c(classes, class(w)[1L])
        texts <<- c(texts, conditionMessage(w))
        invokeRestart("muffleWarning")
      },
      message = function(m) invokeRestart("muffleMessage")
    ),
    error = function(e) {
      err <<- e
      NULL
    }
  )
  list(value = value, warnings = classes, texts = texts, error = err)
}

# Evaluate `expr` quietly and return its value.
hushed <- function(expr) suppressWarnings(suppressMessages(expr))

# The text of a condition with the line breaks of cli taken out.
said <- function(cnd) {
  txt <- if (is.character(cnd)) cnd else conditionMessage(cnd)
  gsub("\\s+", " ", paste(txt, collapse = " "))
}
