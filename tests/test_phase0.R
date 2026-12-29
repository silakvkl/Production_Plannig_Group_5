source("R/data_validation.R")
source("R/shared_components.R")
source("R/analysis_workspace.R", encoding = "UTF-8")
source("R/sample_data.R", encoding = "UTF-8")

fixture <- function(text) {
  path <- tempfile(fileext = ".csv")
  writeBin(charToRaw(enc2utf8(text)), path)
  path
}

expect_data_error <- function(expression, message) {
  result <- tryCatch(force(expression), ppc_data_error = identity)
  stopifnot(inherits(result, "ppc_data_error"), grepl(message, conditionMessage(result), fixed = TRUE))
}

sample_path <- "data/examples/monthly_demand.csv"
sample_rows <- read_dataset(sample_path, "csv")
stopifnot(nrow(sample_rows) == 24L, identical(names(sample_rows), c("Month", "Demand")))
fields <- c("period", "demand")
stopifnot(identical(analysis_suggest_columns(sample_rows, fields, "period"), c(period = "Month", demand = "Demand")))
stopifnot(identical(analysis_suggest_columns(data.frame(Orders = 1:4), fields, "period"), c(period = "", demand = "Orders")))
stopifnot(is.na(analysis_suggest_columns(data.frame(A = 1:4, B = 1:4), fields, "period")[["demand"]]))
planning_rows <- setNames(data.frame(1:4, 10:13, 20:23), c("Period Name", "Demand Forecast", "Working Days"))
stopifnot(identical(analysis_suggest_columns(planning_rows, c(fields, "days"), "period"),
                    c(period = "Period Name", demand = "Demand Forecast", days = "Working Days")))

unicode_path <- fixture("\ufeffId,Label,Demand\r\n001,caf\u00e9,42\r\n002,\"multi\r\nline\",\r\n003,NA,5")
typed <- read_dataset(unicode_path, "csv")
stopifnot(
  identical(typed$Id, c("001", "002", "003")),
  identical(typed$Label, c("caf\u00e9", "multi\nline", "NA")),
  identical(typed$Demand, c(42L, NA_integer_, 5L)),
  identical(column_metadata(typed)[["Missing values"]], c(0, 0, 1))
)
expect_data_error(read_dataset(fixture(""), "csv"), "empty")
expect_data_error(read_dataset(fixture("Date,Demand\n"), "csv"), "at least one data row")
expect_data_error(read_dataset(fixture("Date,Demand\n1,2,3"), "csv"), "inconsistent field counts")
expect_data_error(read_dataset(fixture("Date,Demand\n1,\"2"), "csv"), "incomplete records")
expect_data_error(read_dataset(fixture("Date,Date\n1,2"), "csv"), "unique header")
expect_data_error(read_dataset(fixture(",Demand\n1,2"), "csv"), "non-blank")
stopifnot(identical(read_dataset(fixture("Demand\n3\n\n5"), "csv")$Demand, c(3L, NA_integer_, 5L)))
expect_data_error(upload_type(list(name = "demand.txt", size = 10)), "Unsupported file format")
expect_data_error(upload_type(list(name = "demand.csv", size = 0)), "empty")

nul_path <- tempfile(fileext = ".csv")
writeBin(c(charToRaw("Date,Demand\n1,2"), as.raw(0L), charToRaw(",3")), nul_path)
expect_data_error(read_dataset(nul_path, "csv"), "invalid NUL byte")
invalid_encoding <- tempfile(fileext = ".csv")
writeBin(c(charToRaw("Date,Demand\n1,"), as.raw(0xff)), invalid_encoding)
expect_data_error(read_dataset(invalid_encoding, "csv"), "UTF-8")

stopifnot(identical(excel_column(list(3, NA, 5)), c(3, NA_real_, 5)))
mixed <- list(3, "manual", NA)
stopifnot(identical(excel_column(mixed), mixed), identical(missing_cells(mixed), c(FALSE, FALSE, TRUE)))
day <- as.POSIXct("2026-01-01", tz = "UTC")
stopifnot(identical(excel_column(list(day, NA)), c(day, as.POSIXct(NA, tz = "UTC"))))

for (file in c("app.R", list.files("R", full.names = TRUE))) invisible(parse(file, encoding = "UTF-8"))
cat("Passed R parsing, CSV, input-column detection, Excel normalization and preview metadata tests.\n")

if (!"--base-only" %in% commandArgs(trailingOnly = TRUE)) {
  library(shiny)
  source("R/data_management.R")

  fixture_upload <- function(path, name) {
    data.frame(name = name, size = file.size(path), type = "text/csv", datapath = path)
  }

  shiny::testServer(data_management_server, args = list(entry = NULL), {
    stopifnot(is.null(state()$dataset), state()$revision == 0L)
    session$setInputs(sample_name = "monthly", load_sample = 1)
    stopifnot(nrow(state()$dataset$rows) == 24L, state()$revision == 1L)
    session$setInputs(sample_name = "seasonal", load_sample = 2)
    stopifnot(nrow(state()$dataset$rows) == 48L, state()$revision == 2L)
    session$setInputs(file = fixture_upload(fixture("Demand\n3\n5"), "replacement.csv"))
    stopifnot(nrow(state()$dataset$rows) == 2L, state()$revision == 3L)
    session$setInputs(file = fixture_upload(fixture("Demand\n"), "invalid.csv"))
    stopifnot(state()$dataset$name == "replacement.csv", state()$revision == 3L)
    session$setInputs(clear = 1)
    stopifnot(is.null(state()$dataset), state()$revision == 4L)
  })

  shiny::testServer(data_management_server, args = list(entry = NULL), {
    stopifnot(is.null(state()$dataset), state()$revision == 0L)
  })

  stopifnot(inherits(shiny::shinyAppDir("."), "shiny.appobj"))
  cat("Passed Shiny session lifecycle and application object checks.\n")
}
