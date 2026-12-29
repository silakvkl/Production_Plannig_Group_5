packages <- c("shiny", "bslib", "DT", "readxl", "bsicons", "lpSolve", "rsconnect")
missing <- setdiff(packages, rownames(installed.packages()))
if (length(missing)) {
  repositories <- getOption("repos")
  if (is.null(repositories) || !length(repositories) || identical(unname(repositories["CRAN"]), "@CRAN@")) {
    repositories <- c(CRAN = "https://cloud.r-project.org")
  }
  install.packages(missing, repos = repositories)
}
remaining <- setdiff(packages, rownames(installed.packages()))
if (length(remaining)) stop("Required packages are missing: ", paste(remaining, collapse = ", "))
message("Production Planning System packages are available.")
