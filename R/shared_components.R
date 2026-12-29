app_icon <- function(name, size = "1.15rem") {
  bsicons::bs_icon(name, size = size)
}

route_button <- function(route, label, class = "btn btn-outline-primary", ...) {
  tags$button(type = "button", class = class, "data-route" = route, label, ...)
}

status_badge <- function(status) {
  span(class = paste("status-badge", tolower(gsub(" ", "-", status))), status)
}

page_heading <- function(title, description = NULL, eyebrow = NULL, status = NULL) {
  div(
    class = "page-heading",
    div(
      if (!is.null(eyebrow)) p(class = "eyebrow", eyebrow),
      tags$h1(title, tabindex = "-1"),
      if (!is.null(description)) p(class = "page-description", description)
    ),
    if (!is.null(status)) status_badge(status)
  )
}

section_card <- function(title, ..., class = NULL) {
  bslib::card(
    class = paste(c("section-card", class), collapse = " "),
    bslib::card_body(if (!is.null(title)) tags$h2(class = "section-title", title), ...)
  )
}

notice <- function(text, type = "info") {
  div(
    class = paste("ppc-notice", paste0("notice-", type)),
    role = if (type == "error") "alert" else "status",
    app_icon(switch(type, error = "exclamation-circle", success = "check-circle", "info-circle")),
    span(text)
  )
}

empty_dataset <- function() {
  notice("No dataset is available. Please upload a dataset or load a sample dataset.")
}

dataset_name <- function(dataset) {
  if (is.null(dataset$sheet)) dataset$name else paste(dataset$name, dataset$sheet, sep = " / ")
}

module_entry <- function(id, title, icon, category, order, ui, server = NULL,
                         description = NULL, status = "Available", data_requirements = NULL,
                         submodules = NULL, landing = NULL, module_number = NULL,
                         available_methods = character()) {
  list(
    id = id, title = title, icon = icon, category = category, order = order,
    ui = ui, server = server, description = description, status = status,
    data_requirements = data_requirements, submodules = submodules,
    landing = if (is.null(landing)) id else paste(id, landing, sep = "__"),
    module_number = module_number, available_methods = available_methods
  )
}

module_routes <- function(entry) {
  if (is.null(entry$submodules)) return(setNames(entry$title, entry$id))
  labels <- unlist(entry$submodules, use.names = FALSE)
  keys <- unlist(lapply(entry$submodules, names), use.names = FALSE)
  setNames(labels, paste(entry$id, keys, sep = "__"))
}

sidebar_link <- function(route, label, icon = NULL) {
  route_button(
    route, span(label), "side-link", if (!is.null(icon)) app_icon(icon),
    "aria-current" = if (route == "dashboard") "page" else NULL
  )
}

sidebar_entry <- function(entry) {
  if (is.null(entry$submodules)) {
    return(sidebar_link(entry$landing, entry$title, entry$icon))
  }
  routes <- module_routes(entry)
  tags$details(
    class = "side-group",
    tags$summary(
      app_icon(entry$icon), span(entry$title),
      span(class = "chevron", app_icon("chevron-down", ".7rem"))
    ),
    div(
      class = "side-children",
      lapply(names(entry$submodules), function(group) {
        keys <- paste(entry$id, names(entry$submodules[[group]]), sep = "__")
        tagList(
          if (group != "General") div(class = "side-group-label", group),
          lapply(keys, function(key) sidebar_link(key, routes[[key]]))
        )
      })
    )
  )
}

workspace_sidebar <- function(registry) {
  categories <- unique(vapply(registry, function(entry) entry$category, character(1)))
  tags$aside(
    id = "workspace_sidebar",
    class = "workspace-sidebar",
    div(
      class = "sidebar-brand",
      span(class = "brand-icon", app_icon("boxes", "1.24rem")),
      div(tags$strong("Production Planning"), span("System"))
    ),
    tags$nav(
      class = "sidebar-nav", "aria-label" = "Workspace",
      lapply(categories, function(category) {
        entries <- Filter(function(entry) entry$category == category, registry)
        div(
          class = "side-section",
          div(class = "side-section-label", category),
          lapply(entries, sidebar_entry)
        )
      })
    ),
    div(class = "sidebar-footer", app_icon("grid-1x2", "1rem"), span("Production Planning & Control"))
  )
}

workspace_header <- function() {
  tags$header(
    class = "workspace-header",
    div(
      class = "header-location",
      tags$button(
        type = "button", id = "sidebar_toggle", class = "sidebar-toggle",
        "aria-controls" = "workspace_sidebar", "aria-expanded" = "true",
        "aria-label" = "Collapse sidebar", app_icon("layout-sidebar")
      ),
      span(class = "header-app-name", app_name),
      app_icon("chevron-right", ".65rem"),
      textOutput("active_page", inline = TRUE)
    ),
    uiOutput("dataset_status", inline = TRUE, role = "status")
  )
}
app_name <- "Production Planning System"

