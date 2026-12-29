analysis_require <- function(ok, message) {
  if (!isTRUE(ok)) stop_data(message)
}

analysis_integer <- function(value, minimum, maximum, label) {
  analysis_require(length(value) == 1L && is.finite(value) && value == trunc(value) &&
                     value >= minimum && value <= maximum,
                   sprintf("%s must be a whole number from %s to %s.", label, minimum, maximum))
  as.integer(value)
}

analysis_number_list <- function(text, label) {
  analysis_require(is.character(text) && length(text) == 1L && !is.na(text),
                   paste("Enter comma-separated numeric", label))
  values <- suppressWarnings(as.numeric(trimws(strsplit(text, ",", fixed = TRUE)[[1]])))
  analysis_require(length(values) > 0L && all(is.finite(values)), paste("Enter comma-separated numeric", label))
  values
}

analysis_attempt <- function(engine) {
  tryCatch(engine(), ppc_data_error = function(e) list(error = conditionMessage(e)))
}

