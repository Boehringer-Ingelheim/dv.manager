#' The application User-Interface using an HTML template
#'
#' @param request_id This parameter can be either an string id if the app_ui is being used as a module or
#' a request if the app_ui is being used as an standalone application then it becomes
#' a Internal parameter for `{shiny}`
#'     DO NOT REMOVE.
#'
#' @keywords internal

app_ui <- function(request_id) {
  ..t$add_period("app_ui", TRUE)
  on.exit(..t$add_period("app_ui", FALSE))
  if (is.environment(request_id)) {
    log_inform("Running app_ui as an app")
    id <- character(0)
    #TODO: clean the module version of dv.manager
  } else if (is.character(request_id)) {
    id <- request_id
    log_inform(sprintf("Running app_ui as a module with id: %s", ns(NULL)))
  } else {
    stop("Unknown value type in request_id")
  }

  ns <- shiny::NS(id)

  ######################################

  dataset_lists <- get_config("afmm_static")[["data"]]
  module_info <- get_config("module_info")
  subject_filter_dataset_name <- get_config("filter_dataset_name")
  enable_subgroup <- get_config("subgroup")[["enable"]]

  log_inform(sprintf("Available modules (N): %d", length(module_info[["ui"]])))
  log_inform(sprintf("Dataset options (N): %d", length(dataset_lists)))

  if (enable_subgroup) {
    filter_ui <- shiny::tabsetPanel(
      shiny::tabPanel(
        title = "Filter",
        new_filter_ui(ns(ID$FILTER), subject_filter_dataset_name)
      ),
      shiny::tabPanel(
        title = "Subgroup",
        shiny::div(
          class = "dv_subgroup_menu",
          mod_subgroup_ui(ns(ID$SUBGROUP), subject_filter_dataset_name, length(dataset_lists) > 0)
        )
      )
    )
  } else {
    filter_ui <- new_filter_ui(ns(ID$FILTER), subject_filter_dataset_name)
  }

  collapsable_ui <-
    shiny::div(
      class = "menu-contents",
      shiny::div(
        id = ns("shiny_filter_panel"),
        shiny::div(
          id = ns("dataset_selector"),
          class = "ps-3 pe-3 pt-3 m-3 bg-light border rounded",
          shiny::selectInput(ns(ID$DATASET_LIST_SELECTOR), label = NULL, choices = names(dataset_lists)),
          style = if (length(dataset_lists) <= 1) "display: none" else NULL
        ),
        filter_ui
      )
    )

  odg_button <- local({
    if (isTRUE(get_config("odg")[["enable"]]) && length(dataset_lists) > 0) {
      shiny::tags[["button"]](
        type = "button",
        class = "btn btn-default navbar-btn",
        title = ODG$MSG$ODG_BUTTON,
        shiny::icon("file-lines"),
        onclick = sprintf(
          "Shiny.setInputValue('%s', '%s', {priority: 'event'})",
          ns(ODG$ID$ODG_CODE_MENU),
          ODG$VAL$ODG_ALL
        ),
        title = "Output Document Generation"
      )
    } else if (isTRUE(get_config("odg")[["enable"]]) && length(dataset_lists) == 0) {
      # Wrapped in a span because disabled sets pointer none and title is not shown
      shiny::tags[["span"]](
        shiny::tags[["button"]](
          type = "button",
          class = "btn btn-default navbar-btn",
          disabled = NA,
          shiny::icon("file-circle-minus")
        ),
        title = paste(ODG$MSG$ODG_BUTTON, "(Disabled due to no data)")
      )
    } else {
      NULL
    }
  })

  top_buttons <- list(
    shiny::bookmarkButton("", class = "navbar-btn"),
    odg_button
  )

  dataset_name <-
    shiny::div(
      shiny::tags$span(shiny::icon("info-circle", class = "fa-lg")),
      shiny::textOutput(ns("dataset_name"), container = shiny::tags$span),
      shiny::textOutput(ns("dataset_date"), container = shiny::tags$span),
      class = "grid_page_date"
    )

  sidebar <- shiny::div(
    class = "dv-sidebar-container",
    shiny::tags$input(
      type = "checkbox",
      class = "checkbox",
      id = "click",
      hidden = "",
      checked = ""
    ),
    shiny::div(
      class = "sidebar",
      shiny::div(
        shiny::img(src = "icons/dv_icon.svg", class = "p-2 menu-fade", style = "height: 100%; width: auto"),
        shiny::tags$span(class = "icon-text menu-fade", "DaVinci"),
        shiny::tags$label(
          `for` = "click",
          shiny::icon("times", class = "icon-close"),
          shiny::img(src = "icons/dv_icon.svg", style = "height: 100%; width: auto", class = "icon-open"),
          class = "icon-control"
        ),
        class = "icon-container"
      ),
      collapsable_ui
    )
  )

  # Not convinced as it is removed somewhere else (app_server) (gvbu)
  overlay_script <- shiny::tags[["script"]]("dv_overlay.show('Loading')")

  shiny::fluidPage(
    class = "dv_main",
    insert_header_add_resources(app_title = get_config("title")),
    theme = get_app_theme(),
    class = "display-grid",
    sidebar,
    list(
      overlay_script,
      compose_ui(module_info[["hierarchy"]], module_info[["ui"]], ns, dataset_name, top_buttons)
    )
  )
}
