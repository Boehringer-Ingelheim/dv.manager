# validation (S)
vdoc <- local({
  #                      ##########
  # package_name is used # INSIDE # the sourced file below
  #                      ##########
  package_name <- "dv.manager"

  source(
    system.file("validation", "utils-validation.R", package = package_name, mustWork = TRUE),
    local = TRUE
  )[["value"]]
})
specs <- vdoc[["specs"]]
#  validation (F)

if (
  !isTRUE(as.logical(Sys.getenv("CI"))) &&
    !isTRUE(as.logical(Sys.getenv("LOCAL_SHINY_TESTS")))
) {
  warning("Attempting to run local tests without 'LOCAL_SHINY_TESTS' option")
}

# ODG PDF tests fail without xelatex.
if (!nzchar(Sys.which("xelatex"))) {
  message("xelatex not found some tests will fail because of this")
}

run_shiny_tests <- !isTRUE(as.logical(Sys.getenv("SKIP_SHINY_TESTS")))

skip_if_not_running_shiny_tests <- function() testthat::skip_if_not(run_shiny_tests, message = "Skip tests") # nolint

# `expr` must be a quosure or a regular call, in both cases they must be self-contained as they will be deparsed
# and run in another process
start_app_driver <- function(expr, defer = TRUE) {
  root_app <- if (run_shiny_tests) {
    app_dir <- if (testthat::is_testing()) {
      "app/app.R"
    } else {
      "tests/testthat/app/app.R"
    }

    call <- if (rlang::is_quosure(expr) || rlang::is_expression(expr)) expr else substitute(expr)

    # tryCatch to avoid snapshots being deleted when the app cannot be started
    tryCatch(
      {
        temp <- tempfile()
        saveRDS(expr, temp)

        app <- shinytest2::AppDriver$new(
          app_dir = app_dir,
          seed = 1,
          options = list(
            "__quo_file" = temp,
            "__use_load_all" = isTRUE(as.logical(Sys.getenv("LOCAL_SHINY_TESTS")))
          )
        )
        app$wait_for_idle()
        if (defer) {
          withr::defer_parent(app$stop())
        }
        app
      },
      condition = function(e) {
        if (exists("app") && "stop" %in% names(app)) {
          app$stop()
        }
        print(e)
        NULL
      }
    )
  } else {
    NULL
  }
  root_app
}

..switch_to_module <- function(tab_id, app) {
  app$run_js(sprintf("dv_tab.set_tab_by_tab_id('%s', '%s')", tab_id, ID$NAV_HEADER))
}

# A `shiny::testServer()` session restored from a bookmark of `input`, named by input ids without the session
# namespace. A session loads its dataset list from the bookmark, so this is how a test starts on another one
restored_session <- function(input) {
  session <- shiny::MockShinySession$new()
  names(input) <- session$ns(names(input))
  session$restoreContext <- list(asList = function() list(input = input, values = list()))
  session
}

# The URL the bookmark dialog offers to open (picking another dataset list or applying subgroups), `NULL` if it does
# not show
..bookmark_dialog_url <- function(app) {
  get_url <- function() app$get_js("document.querySelector('.modal-dialog button[data-url]')?.dataset.url ?? null")
  url <- get_url()
  tries <- 10
  while (is.null(url) && tries > 0) {
    tries <- tries - 1
    Sys.sleep(1)
    url <- get_url()
  }
  url
}

# Opens the bookmark the dialog offers in a new app driver, as its "open here" button would
..open_bookmark_dialog <- function(app) {
  url <- ..bookmark_dialog_url(app)
  testthat::expect_type(url, "character")
  bookmark_app <- shinytest2::AppDriver$new(url)
  bookmark_app$wait_for_idle()
  bookmark_app
}
