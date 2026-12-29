analysis_labels <- function(values, label) {
  values <- trimws(as.character(values))
  analysis_require(length(values) > 0L && all(!is.na(values) & nzchar(values)) && !anyDuplicated(values),
                   paste("Enter unique, nonblank", label, "labels."))
  values
}

analysis_numbers <- function(values, label, minimum = 0, whole = FALSE) {
  parsed <- suppressWarnings(as.numeric(values))
  analysis_require(length(parsed) > 0L && all(is.finite(parsed) & parsed >= minimum) &&
                     (!whole || all(parsed == floor(parsed))),
                   sprintf("%s must contain %s numbers greater than or equal to %g.",
                           label, if (whole) "whole" else "finite", minimum))
  parsed
}

analysis_read_csv_text <- function(text, columns = NULL) {
  analysis_require(is.character(text) && length(text) == 1L && !is.na(text) && nzchar(trimws(text)),
                   "Enter the CSV table, or load an example.")
  rows <- tryCatch(
    utils::read.csv(text = text, colClasses = "character", check.names = FALSE, row.names = NULL,
                    strip.white = TRUE, fill = FALSE, na.strings = NULL),
    error = function(e) stop_data(paste("Check the CSV header and column counts.", conditionMessage(e)))
  )
  names(rows) <- analysis_labels(names(rows), "column")
  analysis_require(nrow(rows) > 0L, "Enter at least one data row after the CSV header.")
  if (!is.null(columns)) {
    analysis_require(all(columns %in% names(rows)), paste("Required CSV columns:", paste(columns, collapse = ", ")))
    rows <- rows[columns]
  }
  rows
}

analysis_write_csv_text <- function(rows) {
  lines <- character()
  stream <- textConnection("lines", "w", local = TRUE)
  utils::write.csv(rows, stream, row.names = FALSE, na = "")
  close(stream)
  paste(lines, collapse = "\n")
}

analysis_matrix_rows <- function(matrix, label = "Entity") {
  matrix <- as.matrix(matrix)
  values <- as.data.frame(matrix, check.names = FALSE)
  if (is.numeric(matrix) && any(is.infinite(matrix))) {
    values[] <- lapply(values, function(column) ifelse(is.infinite(column), "M", as.character(column)))
  }
  data.frame(setNames(list(rownames(matrix)), label), values, check.names = FALSE, row.names = NULL)
}

