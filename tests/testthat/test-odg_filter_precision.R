# The document parses the filter from the JSON text the app received, so range bounds that need 17 significant
# digits stay exact. Before, the parsed filter was deparsed into the code with 15 digits.

# `deparse()` writes -1/3 as -0.333333333333333 (above the true value) and 400/3 as 133.333333333333 (below it), so
# a filter on [-1/3, 400/3] rounded to 15 digits drops the subjects at both bounds
precision_dataset_list <- function() {
  # As `run_app()` and `app_server_()` prepare it, the document rebuilds it from `load_fn`
  adsl <- data.frame(USUBJID = factor(c("S1", "S2", "S3")), VAL = c(-1 / 3, 0.5, 400 / 3))
  attr(adsl, "meta") <- list(mtime = as.POSIXct("2026-01-01", tz = "UTC"))
  dataset_list <- add_date_range(list(adsl = adsl))
  attr(dataset_list, "dataset_list_name") <- "DL"
  dataset_list
}

# Bounds written with 17 significant digits, which read back as the same doubles, like the JSON the filter sends
precision_filter_json <- function(min, max) {
  sprintf(
    paste0(
      '{"filters": {"datasets_filter": {"children": []}, "subject_filter": {"children": [',
      '{"kind": "filter", "dataset": "adsl", "operation": "select_range", "variable": "VAL", ',
      '"min": %.17g, "max": %.17g, "include_NA": false}]}}, "dataset_list_name": "DL"}'
    ),
    min,
    max
  )
}

test_that("r_filter_from_json_filter() returns NA until the filter sends a state", {
  expect_identical(r_filter_from_json_filter(NULL), NA_character_)
  expect_identical(r_filter_from_json_filter(""), NA_character_)
  expect_identical(r_filter_from_json_filter(NA_character_), NA_character_)
})

test_that("r_filter_from_json_filter() parses range bounds exactly", {
  json <- precision_filter_json(-1 / 3, 400 / 3)
  res <- r_filter_from_json_filter(json)

  range_filter <- res[["parsed"]][["filters"]][["subject_filter"]][["children"]][[1]]
  expect_identical(range_filter[["min"]], -1 / 3)
  expect_identical(range_filter[["max"]], 400 / 3)
  expect_identical(res[["raw"]], json)
})

# The filtered dataset list of the document, with `doc_dataset_list` standing in for what `load_fn` returns
run_doc_data_code <- function(doc_dataset_list, filter_json) {
  code <- build_odg_data_code(
    load_fn = function() doc_dataset_list,
    dataset_list_name = "DL",
    subject_filter_dataset_name = "adsl",
    filter_key_var = "USUBJID",
    subgroups = list(),
    incorrect_subgroups = character(0),
    filter_json = filter_json
  )
  # Outside the package namespace, as when the Rmd from the zip is knitted again
  doc_env <- new.env(parent = globalenv())
  doc_env[["doc_dataset_list"]] <- doc_dataset_list
  eval(parse(text = code), envir = doc_env)
  doc_env[[ODG$VARNAME$FILTERED_DATASET_LIST]]
}

test_that("the generated code keeps the same rows as the app when filter bounds need 17 digits", {
  json <- precision_filter_json(-1 / 3, 400 / 3)
  dataset_list <- precision_dataset_list()
  # As the filter server and `filtered_dataset_list` compute it in the app
  filter_info <- merge_filter_info(
    get_filter_info_sep(dataset_list, r_filter_from_json_filter(json, "main_server"), "USUBJID")
  )
  app_filtered_dataset_list <- get_filtered_dataset_list(dataset_list, filter_info[["result"]][["filter_info"]])

  expect_identical(nrow(app_filtered_dataset_list[["adsl"]]), 3L)
  expect_identical(run_doc_data_code(dataset_list, json), app_filtered_dataset_list)
})

test_that("the generated code stops with the filter errors when the filter does not apply to the reloaded data", {
  # `load_fn` reloads the data in the document, here it no longer has the filtered variable
  reloaded_dataset_list <- precision_dataset_list()
  reloaded_dataset_list[["adsl"]][["VAL"]] <- NULL

  expect_error(
    run_doc_data_code(reloaded_dataset_list, precision_filter_json(-1 / 3, 400 / 3)),
    "may differ from the data in the app.*does not contain col `VAL`"
  )
})
