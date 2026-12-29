stop_data <- function(message) {
  stop(structure(list(message = message, call = NULL), class = c("ppc_data_error", "error", "condition")))
}

upload_type <- function(file) {
  type <- tolower(tools::file_ext(file$name))
  if (!type %in% c("csv", "xlsx")) stop_data("Unsupported file format. Choose a CSV or XLSX file.")
  if (file$size == 0) stop_data("The selected file is empty.")
  type
}

csv_column <- function(values) {
  present <- values[!is.na(values)]
  if (!length(present) || any(grepl("^[+-]?0[0-9]", trimws(present)))) return(values)
  converted <- type.convert(values, as.is = TRUE, na.strings = "", numerals = "no.loss", tryLogical = FALSE)
  if (is.complex(converted) || (is.numeric(converted) && any(!is.finite(converted[!is.na(values)])))) return(values)
  converted
}

read_csv_dataset <- function(path) {
  bytes <- readBin(path, "raw", n = file.size(path))
  if (any(bytes == as.raw(0L))) stop_data("The CSV contains an invalid NUL byte.")
  text <- rawToChar(bytes)
  Encoding(text) <- "UTF-8"
  if (!validUTF8(text)) stop_data("The CSV must use UTF-8 encoding.")
  text <- sub("^\ufeff", "", text)
  lines <- strsplit(text, "\r\n|\n|\r")[[1L]]
  if (!length(lines) || all(!nzchar(trimws(lines)))) stop_data("The CSV file is empty.")

  records <- textConnection(lines, encoding = "UTF-8")
  on.exit(close(records), add = TRUE)
  malformed <- "The CSV contains incomplete records or inconsistent field counts. Check the commas and quotes."
  widths <- withCallingHandlers(
    count.fields(records, sep = ",", quote = '"', comment.char = "", blank.lines.skip = FALSE),
    warning = function(w) stop_data(malformed)
  )
  complete_widths <- widths[!is.na(widths)]
  if (length(complete_widths) && complete_widths[1L] == 1L) {
    complete_widths[complete_widths == 0L] <- 1L
  }
  if (!length(complete_widths) || is.na(tail(widths, 1L)) || length(unique(complete_widths)) != 1L) {
    stop_data(malformed)
  }

  rows <- tryCatch(
    read.table(
      text = lines, header = TRUE, sep = ",", quote = '"', comment.char = "",
      colClasses = "character", na.strings = "", check.names = FALSE, fill = FALSE, blank.lines.skip = FALSE,
      allowEscapes = FALSE, row.names = NULL, encoding = "UTF-8"
    ),
    error = function(e) stop_data(malformed)
  )
  rows[] <- lapply(rows, csv_column)
  rows
}

excel_sheets <- function(path) {
  tryCatch(
    readxl::excel_sheets(path),
    error = function(e) stop_data("The Excel workbook could not be opened. Choose a valid XLSX file.")
  )
}

excel_cell_type <- function(cell) {
  if (length(cell) == 0L || is.na(cell)) return("missing")
  if (inherits(cell, "POSIXt")) return("date/time")
  if (is.numeric(cell)) return("numeric")
  if (is.logical(cell)) return("logical")
  "text"
}

excel_column <- function(cells) {
  types <- vapply(cells, excel_cell_type, character(1))
  present <- unique(types[types != "missing"])
  missing <- types == "missing"
  if (length(present) > 1L) return(cells)
  if (!length(present)) return(rep(NA_character_, length(cells)))
  cells[missing] <- list(NA)
  values <- unlist(cells, use.names = FALSE)
  if (present == "date/time") return(as.POSIXct(values, origin = "1970-01-01", tz = "UTC"))
  values
}

read_dataset <- function(path, type, sheet = NULL) {
  rows <- tryCatch(
    withCallingHandlers({
      if (type == "csv") {
        read_csv_dataset(path)
      } else {
        rows <- readxl::read_xlsx(
          path, sheet = sheet, col_types = "list", trim_ws = FALSE, .name_repair = "minimal"
        )
        rows[] <- lapply(rows, excel_column)
        as.data.frame(rows, optional = TRUE)
      }
    }, warning = function(w) {
      stop_data("The file contains data that could not be read reliably. Check its structure and encoding.")
    }),
    error = function(e) {
      if (inherits(e, "ppc_data_error")) stop(e)
      stop_data("The file could not be read. Check that it matches the selected format.")
    }
  )
  if (!nrow(rows) || !ncol(rows)) stop_data("The dataset must have column headers and at least one data row.")
  headers <- names(rows)
  if (anyNA(headers) || any(!nzchar(trimws(headers))) || anyDuplicated(trimws(headers))) {
    stop_data("Every column must have a non-blank, unique header.")
  }
  rows
}

missing_cells <- function(column) {
  if (is.list(column)) return(vapply(column, function(cell) excel_cell_type(cell) == "missing", logical(1)))
  is.na(column)
}

column_metadata <- function(rows) {
  type <- function(column) {
    if (inherits(column, "POSIXt") || inherits(column, "Date")) return("Date/time")
    if (is.list(column)) return("Mixed")
    if (is.numeric(column)) return("Numeric")
    if (is.logical(column)) return("Logical")
    "Text"
  }
  data.frame(
    Column = names(rows),
    Type = vapply(rows, type, character(1)),
    "Missing values" = vapply(rows, function(column) sum(missing_cells(column)), numeric(1)),
    check.names = FALSE, row.names = NULL
  )
}

preview_rows <- function(rows, limit = 100L) {
  preview <- head(rows, limit)
  preview[] <- lapply(preview, function(column) {
    if (is.list(column)) {
      return(vapply(column, function(cell) {
        if (excel_cell_type(cell) == "missing") NA_character_ else as.character(cell)
      }, character(1)))
    }
    if (inherits(column, "POSIXt") || inherits(column, "Date")) return(as.character(column))
    column
  })
  preview
}

