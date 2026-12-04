# nolint start

local({
  # Common code for all tests ----
  datasets <- list(
    mpg_carb = list(
      mpg = dplyr::select(
        tibble::as_tibble(datasets::mtcars, rownames = "car"),
        car,
        mpg
      ),
      carb = dplyr::select(
        tibble::as_tibble(datasets::mtcars, rownames = "car"),
        car,
        carb
      )
    ),
    mpg_wt = list(
      mpg = dplyr::select(
        tibble::as_tibble(datasets::mtcars, rownames = "car"),
        car,
        mpg
      ),
      wt = dplyr::select(
        tibble::as_tibble(datasets::mtcars, rownames = "car"),
        car,
        wt
      )
    )
  )

  date_list <- list(
    a = lubridate::ymd_hms("2021-01-13 00:00:00"),
    b = lubridate::ymd_hms("2021-01-14 00:00:00")
  )

  datasets <- purrr::map(
    datasets,
    function(dataset) {
      purrr::map2(
        dataset,
        date_list,
        function(.x, .y) {
          attr(.x, "meta") <- list(mtime = .y)
          .x
        }
      )
    }
  )

  mod_identity <- function(dataset_list_name, mod_id) {
    identity_server <- function(id, value) {
      shiny::moduleServer(
        id,
        function(input, output, session) {
          return(value)
        }
      )
    }

    list(
      ui = function(id) {
        shiny::h1("")
      },
      server = function(afmm) {
        identity_server(
          id = mod_id,
          shiny::reactive({
            afmm[[dataset_list_name]]()
          })
        )
      },
      module_id = mod_id
    )
  }

  module_info <- resolve_module_list(list(
    "identity" = mod_identity(
      "unfiltered_dataset_list",
      "id_1"
    )
  ))

  afmm_static <- list(
    data = datasets,
    module_names = module_info[["module_name"]]
  )

  testing_options <- list(
    afmm_static = afmm_static,
    filter_dataset_name = "mpg",
    module_info = module_info,
    filter_key = "car",
    enable_subgroup = FALSE
  )

  # Tests ----

  # A session loads the dataset list it was bookmarked with, the first one otherwise
  on_dataset_list <- function(dataset_list_name) {
    restored_session(stats::setNames(list(dataset_list_name), ID$DATASET_LIST_SELECTOR))
  }
  # The dataset list as the session prepares it
  loaded <- function(dataset_list_name) prepare_dataset_list(datasets[[dataset_list_name]], dataset_list_name)

  test_that(
    vdoc[["add_spec"]](
      "dv.manager should receive a list of datasets that is available for the modules of the application",
      c(specs$MODULES$MODULE_ACCESS_UNFILTERED_DATASET_LIST, specs$DATASETS$DATASET_LIST_NOT_NULL)
    ),
    {
      shiny::testServer(
        app_server_test(testing_options),
        {
          # Test it is loaded and available in the app
          expect_equal(afmm[["unfiltered_dataset_list"]](), loaded("mpg_wt"))
          # Test when passed through identity module is the same as the input one
          expect_equal(module_output[["id_1"]](), loaded("mpg_wt"))
        },
        session = on_dataset_list("mpg_wt")
      )
    }
  )

  test_that(
    vdoc[["add_spec"]](
      "dv.manager should allow datasets to be labelled",
      c(specs$DATASETS$DATASET_LIST_NAMED, specs$DATASETS$DATASET_LIST_LABELS_DISPLAY)
    ),
    {
      # Test we can select one using the label provided
      shiny::testServer(
        app_server_test(testing_options),
        expect_equal(afmm[["unfiltered_dataset_list"]](), loaded("mpg_carb")),
        session = on_dataset_list("mpg_carb")
      )
    }
  )

  test_that(
    vdoc[["add_spec"]](
      "dv.manager should display datasets labels in the application",
      c(specs$DATASETS$DATASET_LIST_NAMED, specs$DATASETS$DATASET_LIST_LABELS_DISPLAY)
    ),
    {
      shiny::testServer(
        app_server_test(testing_options),
        expect_equal(output$dataset_name, "Dataset name: mpg_wt"),
        session = on_dataset_list("mpg_wt")
      )
    }
  )

  test_that(
    vdoc[["add_spec"]](
      "dv.manager should allow datasets switching in the application",
      c(specs$DATASETS$DATASET_LIST_SWITCHING_ALLOWED)
    ),
    {
      # Selecting another dataset list bookmarks the app with it, the session restored from that bookmark loads it
      for (dataset_list_name in c("mpg_carb", "mpg_wt")) {
        shiny::testServer(
          app_server_test(testing_options),
          expect_equal(afmm[["unfiltered_dataset_list"]](), loaded(dataset_list_name)),
          session = on_dataset_list(dataset_list_name)
        )
      }
    }
  )

  test_that(
    vdoc[["add_spec"]](
      "dv.manager should only one dataset is displayed in the application at any given time",
      c(specs$DATASETS$DATASET_LIST_SINGLE_ACTIVE)
    ),
    {
      # The bookmark that would load the other dataset list is offered, not applied in this session
      bookmarking_options <- testing_options
      bookmarking_options[["onBookmarked"]] <- function(fun) function() NULL
      shiny::testServer(
        app_server_test(bookmarking_options),
        {
          expect_equal(afmm[["unfiltered_dataset_list"]](), loaded("mpg_carb"))
          suppressWarnings(session$setInputs(!!ID$DATASET_LIST_SELECTOR := "mpg_wt")) # doBookmark() is a mock no-op
          expect_equal(afmm[["unfiltered_dataset_list"]](), loaded("mpg_carb"))
        },
        session = on_dataset_list("mpg_carb")
      )
    }
  )

  test_that(
    vdoc[["add_spec"]](
      "switching the dataset list warns that subgroup changes not applied yet are not carried over",
      c(specs$DATASETS$DATASET_LIST_SINGLE_ACTIVE, specs$SUBGROUPS$SUBGROUP_CREATION)
    ),
    {
      modals <- character(0)
      testthat::local_mocked_bindings(
        showModal = function(ui, ...) modals <<- c(modals, paste(format(ui), collapse = "\n")),
        .package = "shiny"
      )
      subgroup_options <- testing_options
      subgroup_options[["enable_subgroup"]] <- TRUE
      # Shows the dialog straight away, `doBookmark()` is a mock no-op
      subgroup_options[["onBookmarked"]] <- function(fun) {
        fun("bookmark-url")
        function() NULL
      }
      warning_text <- "subgroup changes that are not applied"
      low_mpg_filter <- paste0(
        '{"filters": {"datasets_filter": {"children": []}, "subject_filter": {"children": [',
        '{"kind": "filter", "dataset": "mpg", "operation": "select_range", "variable": "mpg", ',
        '"min": 0, "max": 20, "include_NA": false}]}}, "dataset_list_name": "mpg_carb"}'
      )
      switch_dataset_list <- function(session) {
        session$setInputs(!!ID$DATASET_LIST_SELECTOR := "mpg_carb")
        suppressWarnings(session$setInputs(!!ID$DATASET_LIST_SELECTOR := "mpg_wt"))
      }

      shiny::testServer(
        app_server_test(subgroup_options),
        {
          switch_dataset_list(session)
          expect_length(modals, 1)
          expect_false(grepl(warning_text, modals[[1]], fixed = TRUE))

          # A subgroup added to the draft, not applied
          session$setInputs(
            `subgroup-filter-filter_state_json_input` = low_mpg_filter,
            `subgroup-subgroup_cat_num` = "2",
            `subgroup-subgroup_name` = "low_mpg",
            `subgroup-subgroup_label` = "",
            `subgroup-label_1` = "low",
            `subgroup-label_others` = "high"
          )
          session$setInputs(`subgroup-add_subgroup` = 1)
          switch_dataset_list(session)
          expect_length(modals, 2)
          expect_true(grepl(warning_text, modals[[2]], fixed = TRUE))
        },
        session = on_dataset_list("mpg_carb")
      )
    }
  )

  test_that(
    vdoc[["add_spec"]](
      "afmm[[\"dataset_name\"]]() names the loaded dataset list, not the one picked in the selector",
      c(specs$MODULES$MODULE_ACCESS_DATASET_LIST_NAME)
    ),
    {
      bookmarking_options <- testing_options
      bookmarking_options[["onBookmarked"]] <- function(fun) function() NULL
      shiny::testServer(
        app_server_test(bookmarking_options),
        {
          # The selector observer ignores the first value, the one the browser sends at start
          session$setInputs(!!ID$DATASET_LIST_SELECTOR := "mpg_carb")
          suppressWarnings(session$setInputs(!!ID$DATASET_LIST_SELECTOR := "mpg_wt")) # doBookmark() is a mock no-op
          expect_warning(dataset_name <- afmm[["dataset_name"]](), "will be deprecated")
          expect_identical(dataset_name, "mpg_carb")
        },
        session = on_dataset_list("mpg_carb")
      )
    }
  )

  test_that(
    vdoc[["add_spec"]](
      "dv.manager should show the earliest and latest modification date of all data tables from the selected dataset",
      c(specs$DATASETS$DATASET_LIST_MOD_DATE_RANGE)
    ),
    {
      withr::local_locale(.new = list("LC_TIME" = "en_US.UTF-8"))

      shiny::testServer(app_server_test(testing_options), {
        expect_equal(output$dataset_date, "Dataset date: 2021-Jan-13 (UTC) - 2021-Jan-14 (UTC)")
      })
    }
  )

  test_that(
    vdoc[["add_spec"]](
      "dv.manager should show the 'Date unavailable' if no date is available in any of the data table",
      c(specs$DATASETS$DATASET_LIST_MOD_DATE_UNAVAILABLE_UI)
    ),
    {
      datasets <- list(
        mpg_carb = list(
          mpg = dplyr::select(
            tibble::as_tibble(mtcars, rownames = "car"),
            car,
            mpg
          ),
          carb = dplyr::select(
            tibble::as_tibble(mtcars, rownames = "car"),
            car,
            carb
          )
        ),
        mpg_wt = list(
          mpg = dplyr::select(
            tibble::as_tibble(mtcars, rownames = "car"),
            car,
            mpg
          ),
          wt = dplyr::select(
            tibble::as_tibble(mtcars, rownames = "car"),
            car,
            wt
          )
        )
      )

      mod_identity <- function(dataset_list_name, mod_id) {
        identity_server <- function(id, value) {
          shiny::moduleServer(
            id,
            function(input, output, session) {
              return(value)
            }
          )
        }

        list(
          ui = function(id) {
            shiny::h1("")
          },
          server = function(afmm) {
            identity_server(
              id = mod_id,
              shiny::reactive({
                afmm[[dataset_list_name]]()
              })
            )
          },
          module_id = mod_id
        )
      }

      module_info <- resolve_module_list(list(
        "identity" = mod_identity(
          "unfiltered_dataset_list",
          "id_1"
        )
      ))

      afmm_static <- list(
        data = datasets,
        module_names = module_info[["module_name"]]
      )

      testing_options <- list(
        afmm_static = afmm_static,
        filter_dataset_name = "mpg",
        module_list = module_info,
        filter_key = "car",
        enable_subgroup = FALSE
      )

      shiny::testServer(app_server_test(testing_options), {
        expect_equal(output$dataset_date, "Dataset date: Date unavailable")
      }) |>
        expect_warning(regexp = "(?:mpg|carb|wt) has no date. no meta attribute or no mtime entry") |>
        expect_warning(regexp = "(?:mpg|carb|wt) has no date. no meta attribute or no mtime entry")
    }
  )
})

# nolint end
