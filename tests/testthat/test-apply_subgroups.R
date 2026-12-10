local({
  dataset_list <- structure(
    list(adsl = data.frame(USUBJID = paste0("S", 1:4), AGE = c(20, 30, 40, 50))),
    dataset_list_name = "DL"
  )

  range_json <- function(variable, min, max) {
    sprintf(
      paste0(
        '{"filters": {"datasets_filter": {"children": []}, "subject_filter": {"children": [',
        '{"kind": "filter", "dataset": "adsl", "operation": "select_range", "variable": "%s", ',
        '"min": %s, "max": %s, "include_NA": false}]}}, "dataset_list_name": "DL"}'
      ),
      variable,
      min,
      max
    )
  }

  # The last label is the category of the subjects no filter selects
  subgroup <- function(cat_filters, cat_labels = c(paste0("cat", seq_along(cat_filters)), "other")) {
    list(label = "Subgroup", cat_labels = cat_labels, cat_filters = cat_filters)
  }

  run <- function(subgroups) apply_subgroups(dataset_list, "adsl", "USUBJID", subgroups)

  test_that(
    "apply_subgroups adds the valid subgroups that follow one that fails" |>
      vdoc[["add_spec"]](specs$SUBGROUPS$SUBGROUP_CREATION),
    {
      res <- run(list(
        g1 = subgroup(range_json("AGE", 0, 30)),
        g2 = subgroup(range_json("MISSING", 0, 30)),
        g3 = subgroup(range_json("AGE", 35, 60))
      ))

      adsl <- res[["result"]][["dataset_list"]][["adsl"]]
      expect_identical(names(adsl), c("USUBJID", "AGE", "g1", "g3"))
      expect_identical(as.character(adsl[["g1"]]), c("cat1", "cat1", "other", "other"))
      expect_identical(as.character(adsl[["g3"]]), c("other", "other", "cat1", "cat1"))
      expect_identical(res[["result"]][["correct_subgroups"]], c("g1", "g3"))
      expect_identical(res[["result"]][["incorrect_subgroups"]], "g2")
      expect_length(res[["error_list"]][["get_messages"]](), 1)
      expect_match(res[["error_list"]][["get_messages"]](), "Skipping subgroup: `g2`", fixed = TRUE)
      expect_identical(attr(res[["result"]][["dataset_list"]], "dataset_list_name"), "DL")
    }
  )

  test_that(
    "apply_subgroups reports every skipped subgroup as incorrect and keeps the others" |>
      vdoc[["add_spec"]](specs$SUBGROUPS$SUBGROUP_CREATION),
    {
      res <- run(list(
        AGE = subgroup(range_json("AGE", 0, 30)), # already a column
        duplicated_labels = subgroup(range_json("AGE", 0, 30), cat_labels = c("a", "a")),
        overlapping = subgroup(c(range_json("AGE", 0, 30), range_json("AGE", 25, 60))),
        valid = subgroup(range_json("AGE", 0, 30))
      ))

      adsl <- res[["result"]][["dataset_list"]][["adsl"]]
      expect_identical(names(adsl), c("USUBJID", "AGE", "valid"))
      expect_identical(res[["result"]][["correct_subgroups"]], "valid")
      expect_identical(res[["result"]][["incorrect_subgroups"]], c("AGE", "duplicated_labels", "overlapping"))
      expect_length(res[["error_list"]][["get_messages"]](), 3)
    }
  )

  # As `run_app()` and `app_server_()` prepare it, the document rebuilds it from `load_fn`
  app_selected_dataset_list <- local({
    dl <- dataset_list
    attr(dl[["adsl"]], "meta") <- list(mtime = as.POSIXct("2026-01-01", tz = "UTC"))
    dl <- add_date_range(from_char_vars_to_factor_vars_dataset_list(dl))
    attr(dl, "dataset_list_name") <- "DL"
    dl
  })

  # The filtered dataset list of the app and of the document, `doc_dataset_list` standing in for what `load_fn` returns
  doc_filtered_dataset_list <- function(subgroups, doc_dataset_list) {
    empty_filter <- paste0(
      '{"filters": {"datasets_filter": {"children": []}, "subject_filter": {"children": []}},',
      ' "dataset_list_name": "DL"}'
    )

    # As `app_server_()` applies the subgroups at the start of the session and then the filter
    res_apply_subgroups <- apply_subgroups(app_selected_dataset_list, "adsl", "USUBJID", subgroups)
    app_dataset_list <- res_apply_subgroups[["result"]][["dataset_list"]]
    filter_info <- merge_filter_info(
      get_filter_info_sep(app_dataset_list, r_filter_from_json_filter(empty_filter, "main_server"), "USUBJID")
    )

    code <- build_odg_data_code(
      load_fn = function() doc_dataset_list,
      dataset_list_name = "DL",
      subject_filter_dataset_name = "adsl",
      filter_key_var = "USUBJID",
      subgroups = subgroups,
      incorrect_subgroups = res_apply_subgroups[["result"]][["incorrect_subgroups"]],
      filter_json = empty_filter
    )
    # Outside the package namespace, as when the Rmd from the zip is knitted again
    doc_env <- new.env(parent = globalenv())
    doc_env[["doc_dataset_list"]] <- doc_dataset_list

    list(
      app = get_filtered_dataset_list(app_dataset_list, filter_info[["result"]][["filter_info"]]),
      doc = tryCatch(
        {
          eval(parse(text = code), envir = doc_env)
          doc_env[[ODG$VARNAME$FILTERED_DATASET_LIST]]
        },
        error = function(e) e
      )
    )
  }

  test_that("the generated code keeps the subgroups the app left out when the data is the same", {
    expect_warning(
      res <- doc_filtered_dataset_list(
        list(valid = subgroup(range_json("AGE", 0, 30)), failing = subgroup(range_json("MISSING", 0, 30))),
        doc_dataset_list = app_selected_dataset_list
      ),
      "Subgroup `failing` is left out, as the app could not apply it",
      fixed = TRUE
    )

    expect_identical(names(res[["app"]][["adsl"]]), c("USUBJID", "AGE", "valid"))
    expect_identical(res[["doc"]], res[["app"]])
  })

  test_that("the generated code keeps subgroup names with quotes, backslashes or backticks as they are", {
    # A bookmark can name a subgroup anything, only the UI restricts names to `[A-Za-z0-9_.]`
    crafted <- c('x" = stop("injected"), "y', "back\\slash", "back`tick")
    subgroups <- stats::setNames(rep(list(subgroup(range_json("AGE", 0, 30))), length(crafted)), crafted)

    res <- doc_filtered_dataset_list(subgroups, doc_dataset_list = app_selected_dataset_list)

    expect_identical(names(res[["app"]][["adsl"]]), c("USUBJID", "AGE", crafted))
    expect_identical(res[["doc"]], res[["app"]])
  })

  test_that("the generated code stops when the subgroups do not apply to the reloaded data as in the app", {
    # `load_fn` reloads the data in the document, here without the variable a subgroup is defined on
    reloaded_dataset_list <- app_selected_dataset_list
    reloaded_dataset_list[["adsl"]][["AGE"]] <- NULL

    res <- doc_filtered_dataset_list(list(valid = subgroup(range_json("AGE", 0, 30))), reloaded_dataset_list)

    expect_s3_class(res[["doc"]], "error")
    expect_match(
      conditionMessage(res[["doc"]]),
      "Subgroups applied in the app cannot be applied.*may differ from the data in the app"
    )
    expect_match(conditionMessage(res[["doc"]]), "Skipping subgroup: `valid`", fixed = TRUE)
  })
})
