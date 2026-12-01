# nolint start

# Testing checkers ----

# Testing check_filter_key ----

test_that(
  vdoc[["add_spec"]](
    "check_filter_key should pass the check when all data tables contain the filter key and return the checked element",
    c(specs$FILTERING$FILTER_GLOBAL_TABLE)
  ),
  {
    data <- list(
      "D1" = list(DD1 = tibble::tibble(A = 1, C = 2), DD2 = tibble::tibble(A = 1, B = 2)),
      "D2" = list(DD1 = tibble::tibble(A = 1, B = 2), DD2 = tibble::tibble(A = 1, C = 2))
    )

    for (dataset_list in data) {
      check_filter_key("A", dataset_list) |>
        expect_error(regexp = NA) |>
        expect_equal("A")
    }
  }
)

test_that(
  vdoc[["add_spec"]](
    "check_filter_key should error the check when no data table contain the filter key",
    c(specs$FILTERING$FILTER_GLOBAL_KEY)
  ),
  {
    data <- list(
      "D1" = list(DD1 = tibble::tibble(A = 1, B = 2), DD2 = tibble::tibble(A = 1, B = 2)),
      "D2" = list(DD1 = tibble::tibble(A = 1, B = 2), DD2 = tibble::tibble(A = 1, D = 2))
    )

    for (dataset_list in data) {
      check_filter_key("C", dataset_list) |>
        expect_error(regexp = "Selected filtering key is not present in all datasets")
    }
  }
)

test_that(
  vdoc[["add_spec"]](
    "check_filter_key should error the check when not all data tables contain the filter key",
    c(specs$FILTERING$FILTER_GLOBAL_KEY)
  ),
  {
    data <- list(
      "D1" = list(DD1 = tibble::tibble(A = 1, C = 2), DD2 = tibble::tibble(A = 1, B = 2)),
      "D2" = list(DD1 = tibble::tibble(A = 1, B = 2), DD2 = tibble::tibble(A = 1, C = 2))
    )

    for (dataset_list in data) {
      if ("C" %in% names(dataset_list)) {
        check_filter_key("C", dataset_list) |>
          expect_error(regexp = NA) |>
          expect_equal("C")
      } else {
        check_filter_key("C", dataset_list) |>
          expect_error(regexp = "Selected filtering key is not present in all datasets")
      }
    }
  }
)

test_that(
  vdoc[["add_spec"]](
    "check_filter_key should pass the check when the filter key is present in all datasets",
    c(specs$FILTERING$FILTER_GLOBAL_KEY)
  ),
  {
    data <- list(
      "D1" = list(DD1 = tibble::tibble(A = 1, C = 2), DD2 = tibble::tibble(A = 1, B = 2)),
      "D2" = list(DD1 = tibble::tibble(A = 1, B = 2), DD2 = tibble::tibble(A = 1, C = 2))
    )

    for (dataset_list in data) {
      check_filter_key("A", dataset_list) |>
        expect_error(regexp = NA) |>
        expect_equal("A")
    }
  }
)

test_that(
  vdoc[["add_spec"]](
    "check_filter_key should error the check when the filter key is NULL",
    c(specs$FILTERING$FILTER_GLOBAL_KEY)
  ),
  {
    data <- list(
      "D1" = list(DD1 = tibble::tibble(A = 1, C = 2), DD2 = tibble::tibble(A = 1, B = 2)),
      "D2" = list(DD1 = tibble::tibble(A = 1, B = 2), DD2 = tibble::tibble(A = 1, C = 2))
    )

    for (dataset_list in data) {
      check_filter_key(NULL, dataset_list) |>
        expect_error(regexp = "filter_key is not specified")
    }
  }
)

test_that(
  vdoc[["add_spec"]](
    "check_filter_key should error the check when the filter key is a numeric value and not a name",
    c(specs$FILTERING$FILTER_GLOBAL_KEY)
  ),
  {
    data <- list(
      "D1" = list(DD1 = tibble::tibble(A = 1, C = 2), DD2 = tibble::tibble(A = 1, B = 2)),
      "D2" = list(DD1 = tibble::tibble(A = 1, B = 2), DD2 = tibble::tibble(A = 1, C = 2))
    )

    for (dataset_list in data) {
      check_filter_key(1, data) |>
        expect_error(regexp = "Selected filtering key is not present in all datasets")
    }
  }
)

## Testing check_meta_mtime ----

component <- "check_meta_mtime"

test_that(
  vdoc[["add_spec"]](
    "check_meta_mtime should pass the check when all data tables in all datasets have a date. Should return the checked element",
    c(specs$DATASETS$DATASET_LIST_MOD_DATE_SINGLE, specs$DATASETS$DATASET_LIST_MOD_DATE_RANGE)
  ),
  {
    date_list <- list(
      a = lubridate::ymd_hms("2021-01-13 00:00:00"),
      b = lubridate::ymd_hms("2021-01-14 00:00:00"),
      c = lubridate::ymd_hms("2021-01-16 00:00:00")
    )

    domain_list <- list(
      a = datasets::mtcars,
      b = datasets::mtcars,
      c = datasets::mtcars
    ) |>
      purrr::map2(
        date_list,
        ~ {
          attr(.x, "meta") <- list(mtime = .y)
          .x
        }
      )

    data <- list(
      DS1 = domain_list,
      DS2 = domain_list
    )

    check_meta_mtime_attribute(data[["DS1"]], "DS1") |>
      expect_true()
    check_meta_mtime_attribute(data[["DS2"]], "DS2") |>
      expect_true()
  }
)

test_that(
  vdoc[["add_spec"]](
    "check_meta_mtime should not pass the check when at least one of the tables do not have a date",
    c(specs$DATASETS$DATASET_LIST_MOD_DATE_UNAVAILABLE_UI)
  ),
  {
    date_list <- list(
      a = lubridate::ymd_hms("2021-01-13 00:00:00"),
      b = lubridate::ymd_hms("2021-01-14 00:00:00"),
      c = lubridate::ymd_hms("2021-01-16 00:00:00")
    )

    domain_list <- list(
      a = datasets::mtcars,
      b = datasets::mtcars,
      c = datasets::mtcars
    ) |>
      purrr::map2(
        date_list,
        ~ {
          attr(.x, "meta") <- list(mtime = .y)
          .x
        }
      )

    data <- list(
      DS1 = domain_list,
      DS2 = domain_list
    )

    attr(data[["DS1"]][["a"]], "meta") <- list()

    check_meta_mtime_attribute(data[["DS1"]], "DS1") |>
      expect_false() |>
      expect_warning("Check date: Not passed. One or more datasets are not dated.", fixed = TRUE) |>
      expect_warning("DS1 -> a has no date. no meta attribute or no mtime entry", fixed = TRUE)
  }
)

## Testing check_filter_dataset_name ----

test_that(
  vdoc[["add_spec"]](
    "check_filter_dataset_name should pass when all datasets contain the filter_data field. Should return the checked element",
    c(specs$FILTERING$FILTER_GLOBAL_TABLE)
  ),
  {
    data <- list(
      D1 = list(a = 1, b = 2),
      D2 = list(a = 1, b = 2),
      D3 = list(a = 1, b = 2)
    )

    check_filter_dataset_name("a", data[["D1"]], "D1") |>
      expect_error(regexp = NA) |>
      expect_equal("a")
  }
)

test_that(
  vdoc[["add_spec"]](
    "check_filter_dataset_name should fail when at least 1 dataset does not contain the filter_data field",
    c(specs$FILTERING$FILTER_GLOBAL_TABLE)
  ),
  {
    data <- list(
      D1 = list(a = 1, b = 2),
      D2 = list(a = 1, b = 2),
      D3 = list(c = 1, b = 2)
    )
    check_filter_dataset_name("a", data[["D3"]], "D3") |>
      expect_error(regexp = "D3 has no `a` table", fixed = TRUE)
  }
)

test_that(
  vdoc[["add_spec"]](
    "check_filter_dataset_name should fail when filter_data is NULL",
    c(specs$FILTERING$FILTER_GLOBAL_TABLE)
  ),
  {
    data <- list(
      D1 = list(a = 1, b = 2),
      D2 = list(a = 1, b = 2),
      D3 = list(c = 1, b = 2)
    )
    check_filter_dataset_name(NULL, data[["D1"]], "D1") |>
      expect_error(regexp = "No filter_dataset_name specified!")
  }
)

## Testing check_data ----

test_that(
  vdoc[["add_spec"]]("check_data should error when the data is NULL", c(specs$DATASETS$DATASET_ENTRY_STRUCTURE)),
  {
    check_data_while_ignoring_dataset_list_fns(NULL) |>
      expect_error(
        regexp = "data argument is NULL\\. If you are trying to run an application without data, use an empty list 'dv\\.manager::run_app\\(data = list\\(\\), \\.\\.\\.\\)'" # nolint
      )
  }
)

test_that(
  vdoc[["add_spec"]](
    "check_data should error when we do not pass a list of lists of dataframes or a list of functions.",
    c(specs$DATASETS$DATASET_ENTRY_STRUCTURE)
  ),
  {
    check_data_while_ignoring_dataset_list_fns(list(A = 1)) |> # A list that is not a list of dataframes or a list of functions
      expect_error("data must be list of lists of dataframes, or a list of functions that returns a list of dataframes")
  }
)

test_that(
  vdoc[["add_spec"]](
    "check_data should error when any of the entries are not named",
    c(specs$DATASETS$DATASET_ENTRY_STRUCTURE)
  ),
  {
    check_data_while_ignoring_dataset_list_fns(list(list(data.frame(a = 1)))) |>
      expect_error("data argument must be a list an all its entries must be named")
  }
)

test_that(
  vdoc[["add_spec"]](
    "check_data should error when dataset lists share a name, reporting all repeated names in a single error",
    c(specs$DATASETS$DATASET_LISTS_NAMES_UNIQUE)
  ),
  {
    data <- list(
      D1 = list(a = data.frame(a = 1)),
      D2 = function() list(a = data.frame(a = 1)),
      D1 = function() list(a = data.frame(a = 1)),
      D2 = list(a = data.frame(a = 1))
    )
    check_data_while_ignoring_dataset_list_fns(data) |>
      expect_error(regexp = "data argument has dataset lists with repeated names: `D1`, `D2`.", fixed = TRUE)
  }
)

test_that(
  vdoc[["add_spec"]](
    "run_app should throw an error when dataset lists share a name",
    c(specs$DATASETS$DATASET_LISTS_NAMES_UNIQUE)
  ),
  {
    dataset_list <- list(adsl = data.frame(USUBJID = 1))
    run_app(
      data = list(D1 = dataset_list, D1 = function() dataset_list),
      module_list = list("Simple" = dv.manager:::mod_simple("adsl", "filtered_dataset_list", "mod1")),
      filter_dataset_name = "adsl",
      .launch = FALSE
    ) |>
      expect_error(regexp = "data argument has dataset lists with repeated names: `D1`.", fixed = TRUE)
  }
)

test_that(
  vdoc[["add_spec"]](
    "check_data should pass the check when a named list of lists of dataframes or a list of functions is passed. Should return the checked element",
    c(specs$DATASETS$DATASET_ENTRY_STRUCTURE)
  ),
  {
    # List of lists of dataframes
    data <- list(a = list(a = data.frame(a = 1)))
    check_data_while_ignoring_dataset_list_fns(data) |>
      expect_error(NA) |>
      expect_equal(data)

    # List of functions
    data <- list(a = function(x) {
      x
    })
    check_data_while_ignoring_dataset_list_fns(data) |>
      expect_error(NA) |>
      expect_equal(data)
  }
)

test_that(
  vdoc[["add_spec"]](
    "run_app should throw an error when a dataset_list function returns something other than a valid dataset_list",
    c(specs$DATASETS$DATASET_ENTRY_STRUCTURE)
  ),
  {
    run_app(
      data = list(
        "D1" = function() list(DD1 = tibble::tibble(A = 1, B = 2), DD2 = tibble::tibble(A = 1, B = 2)),
        "D2" = function() NULL
      ),
      module_list = list("Simple" = dv.manager:::mod_simple("adsl", "filtered_dataset_list", "mod1")),
      filter_key = "C",
      .launch = FALSE
    ) |>
      expect_error(
        regexp = "data must be list of lists of dataframes, or a list of functions that returns a list of dataframes"
      )
  }
)

## Testing check_dataset_names_and_labels ----

local({
  labelled <- function(df, label) {
    attr(df, "label") <- label
    df
  }

  test_that(
    vdoc[["add_spec"]](
      "check_dataset_names_and_labels should pass when dataset names and labels are unique and return the checked element",
      c(specs$DATASETS$DATASET_LIST_NAMES_UNIQUE, specs$DATASETS$DATASET_LIST_LABELS_UNIQUE)
    ),
    {
      dataset_list <- list(
        d1 = labelled(data.frame(a = 1), "d1 label"),
        d2 = labelled(data.frame(a = 1), "d2 label"),
        d3 = data.frame(a = 1) # Unlabelled: labelled by its name
      )
      check_dataset_names_and_labels(dataset_list, "DS1") |>
        expect_error(regexp = NA) |>
        expect_identical(dataset_list)
    }
  )

  test_that(
    vdoc[["add_spec"]](
      "check_dataset_names_and_labels should error when two datasets share the same name, even with different labels",
      c(specs$DATASETS$DATASET_LIST_NAMES_UNIQUE)
    ),
    {
      dataset_list <- list(
        d1 = labelled(data.frame(a = 1), "d1 label"),
        d1 = labelled(data.frame(a = 1), "other d1 label"),
        d2 = labelled(data.frame(a = 1), "d2 label"),
        d2 = labelled(data.frame(a = 1), "other d2 label")
      )
      check_dataset_names_and_labels(dataset_list, "D1") |>
        expect_error(regexp = "D1 has datasets with repeated names: `d1`, `d2`.", fixed = TRUE)
    }
  )

  test_that(
    vdoc[["add_spec"]](
      "check_dataset_names_and_labels should error when two datasets share the same label attribute",
      c(specs$DATASETS$DATASET_LIST_LABELS_UNIQUE)
    ),
    {
      dataset_list <- list(
        d1 = labelled(data.frame(a = 1), "shared label"),
        d2 = labelled(data.frame(a = 1), "shared label")
      )
      check_dataset_names_and_labels(dataset_list, "D1") |>
        expect_error(regexp = "D1 has datasets with repeated labels: 'shared label' (`d1`, `d2`).", fixed = TRUE)
    }
  )

  test_that(
    vdoc[["add_spec"]](
      "check_dataset_names_and_labels should error when a dataset label matches the name of an unlabelled dataset",
      c(specs$DATASETS$DATASET_LIST_LABELS_UNIQUE)
    ),
    {
      dataset_list <- list(
        d1 = data.frame(a = 1),
        d2 = labelled(data.frame(a = 1), "d1")
      )
      check_dataset_names_and_labels(dataset_list, "D1") |>
        expect_error(regexp = "D1 has datasets with repeated labels: 'd1' (`d1`, `d2`).", fixed = TRUE)
    }
  )

  test_that(
    vdoc[["add_spec"]](
      "check_dataset_names_and_labels should report all repeated labels in a single error",
      c(specs$DATASETS$DATASET_LIST_LABELS_UNIQUE)
    ),
    {
      dataset_list <- list(
        d1 = labelled(data.frame(a = 1), "d1 label"),
        d12 = labelled(data.frame(a = 1), "d1 label"),
        d13 = labelled(data.frame(a = 1), "d1 label"),
        d2 = labelled(data.frame(a = 1), "d2 label"),
        d22 = labelled(data.frame(a = 1), "d2 label"),
        d3 = labelled(data.frame(a = 1), "d3 label")
      )
      check_dataset_names_and_labels(dataset_list, "D1") |>
        expect_error(
          regexp = "D1 has datasets with repeated labels: 'd1 label' (`d1`, `d12`, `d13`); 'd2 label' (`d2`, `d22`).",
          fixed = TRUE
        )
    }
  )

  test_that(
    vdoc[["add_spec"]](
      "run_app should throw an error when datasets in a dataset_list share a label",
      c(specs$DATASETS$DATASET_LIST_LABELS_UNIQUE)
    ),
    {
      dataset_list <- list(
        adsl = data.frame(USUBJID = 1),
        d1 = labelled(data.frame(USUBJID = 1), "shared label"),
        d2 = labelled(data.frame(USUBJID = 1), "shared label")
      )
      module_list <- list("Simple" = dv.manager:::mod_simple("adsl", "filtered_dataset_list", "mod1"))

      # Plain dataset_list
      run_app(
        data = list(D1 = dataset_list),
        module_list = module_list,
        filter_dataset_name = "adsl",
        .launch = FALSE
      ) |>
        expect_error(regexp = "D1 has datasets with repeated labels: 'shared label' (`d1`, `d2`).", fixed = TRUE)

      # dataset_list returned by a function
      run_app(
        data = list(D1 = function() dataset_list),
        module_list = module_list,
        filter_dataset_name = "adsl",
        .launch = FALSE
      ) |>
        expect_error(regexp = "D1 has datasets with repeated labels: 'shared label' (`d1`, `d2`).", fixed = TRUE)
    }
  )

  test_that(
    vdoc[["add_spec"]](
      "run_app should throw an error when datasets in a dataset_list share a name",
      c(specs$DATASETS$DATASET_LIST_NAMES_UNIQUE)
    ),
    {
      dataset_list <- list(
        adsl = data.frame(USUBJID = 1),
        d1 = labelled(data.frame(USUBJID = 1), "d1 label"),
        d1 = labelled(data.frame(USUBJID = 1), "other d1 label")
      )
      module_list <- list("Simple" = dv.manager:::mod_simple("adsl", "filtered_dataset_list", "mod1"))

      # Plain dataset_list
      run_app(
        data = list(D1 = dataset_list),
        module_list = module_list,
        filter_dataset_name = "adsl",
        .launch = FALSE
      ) |>
        expect_error(regexp = "D1 has datasets with repeated names: `d1`.", fixed = TRUE)

      # dataset_list returned by a function
      run_app(
        data = list(D1 = function() dataset_list),
        module_list = module_list,
        filter_dataset_name = "adsl",
        .launch = FALSE
      ) |>
        expect_error(regexp = "D1 has datasets with repeated names: `d1`.", fixed = TRUE)
    }
  )
})

## Testing "check_module" ----

test_that(
  vdoc[["add_spec"]](
    "check_module should warn when the module_list is empty",
    c(specs$MODULES$MODULE_LIST_EMPTY_ALLOWED)
  ),
  {
    check_resolved_modules(resolve_module_list(list())) |>
      expect_warning(regexp = "module_list has length 0\\. No modules are included in the app\\.") # nolint
  }
)

test_that(
  vdoc[["add_spec"]](
    "check_module should error when the module_id in the list are repeated",
    c(specs$MODULES$MODULE_DEFINITION_STRUCTURE)
  ),
  {
    check_resolved_modules(resolve_module_list(list(
      a = list(ui = 1, server = function(x) x, module_id = "a"),
      b = list(ui = 1, server = function(x) x, module_id = "a")
    ))) |>
      expect_error(regexp = "module_list has repeated module_ids") # nolint
  }
)

test_that(
  vdoc[["add_spec"]](
    "check_module should error when at least one module_id is an empty string",
    c(specs$MODULES$MODULE_DEFINITION_STRUCTURE)
  ),
  {
    check_resolved_modules(resolve_module_list(list(
      a = list(ui = 1, server = function(x) x, module_id = "")
    ))) |>
      expect_error(regexp = "module ids must have at least one character") # nolint
  }
)

test_that(
  vdoc[["add_spec"]](
    "check_module should error when a module_id is `odg` or starts with `odg-`",
    c(specs$MODULES$MODULE_DEFINITION_STRUCTURE)
  ),
  {
    check_ids <- function(ids) {
      module_list <- lapply(ids, function(id) list(ui = 1, server = function(x) x, module_id = id))
      check_resolved_modules(resolve_module_list(stats::setNames(module_list, ids)))
    }

    check_ids(c("a", "odg", "odg-x")) |>
      expect_error(regexp = "module ids cannot be `odg` or start with `odg-`, found: `odg`, `odg-x`", fixed = TRUE)

    # Only the `odg` namespace is reserved
    check_ids(c("odg_x", "odgx", "x-odg")) |>
      expect_no_error()
  }
)

test_that("check_set_filter_default_state should error when filter_default_state is not a JSON parsable string", {
  check_set_filter_default_state("UNPARSABLE") |>
    expect_error(regexp = "^`filter_default_state` cannot be parsed as JSON")
})

test_that("check_set_filter_default_state should error when filter_default_state is not a JSON parsable string", {
  check_set_filter_default_state("UNPARSABLE") |>
    expect_error(regexp = "^`filter_default_state` cannot be parsed as JSON")
})

test_that("check_parsable_json_input should error when passed a JSON parsable string", {
  check_parsable_json_input("UNPARSABLE") |>
    expect_error(regexp = "^Error parsing JSON:")
})


test_that("check_set_filter_default_state should return the JSON string", {
  expect_identical(check_set_filter_default_state("{}"), "{}")
})

test_that("check_set_filter_default_state should error when filter_default_state is not a JSON parsable file", {
  tmp_file <- tempfile()
  writeLines("UNPARSABLE", tmp_file)
  on.exit(unlink(tmp_file), add = TRUE)
  check_set_filter_default_state(tmp_file) |>
    expect_error(regexp = "^`filter_default_state` cannot be parsed as JSON")
})

test_that("check_set_filter_default_state should return the JSON string inside a file", {
  tmp_file <- tempfile()
  writeLines("{}", tmp_file)
  on.exit(unlink(tmp_file), add = TRUE)
  expect_identical(check_set_filter_default_state(tmp_file), "{}")
})

test_that("check_set_subgroup_info should return a list with enable entry", {
  expect_identical(check_set_subgroup_info(TRUE), list(enable = TRUE))
  expect_identical(check_set_subgroup_info(FALSE), list(enable = FALSE))
})

# nolint end
