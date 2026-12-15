local({
  dataset_list <- structure(
    list(adsl = data.frame(USUBJID = paste0("S", 1:4), AGE = c(20, 30, 40, 50), SEX = c("F", "M", "F", "M"))),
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

  two_category_subgroup <- function(variable) {
    list(label = NULL, cat_labels = c("TRUE", "FALSE"), cat_filters = range_json(variable, 0, 30))
  }

  # Clicks "add subgroup" for a two-category subgroup `new`, with `subgroup_filter_json` set in the subgroup filter
  add_subgroup <- function(existing_subgroups, subgroup_filter_json) {
    out <- new.env()
    out$notifications <- character(0)
    testthat::local_mocked_bindings(
      showNotification = function(ui, ...) out$notifications <- c(out$notifications, format(ui)),
      .package = "shiny"
    )
    args <- list(
      id = "sg",
      dataset_list = dataset_list,
      subgroups = existing_subgroups,
      incorrect_subgroups = character(0),
      subject_filter_dataset_name = "adsl",
      filter_key_var = "USUBJID"
    )
    shiny::testServer(mod_subgroup_server, args = args, {
      session$setInputs(
        `filter-filter_state_json_input` = subgroup_filter_json,
        subgroup_cat_num = "2",
        subgroup_name = "new",
        subgroup_label = "",
        label_1 = "young",
        label_others = "other"
      )
      session$setInputs(add_subgroup = 1)
      out$subgroups <- names(draft_subgroups())
    })
    as.list(out)
  }

  test_that(
    "a subgroup can be added while an existing one cannot be applied to the current data" |>
      vdoc[["add_spec"]](specs$SUBGROUPS$SUBGROUP_CREATION),
    {
      # e.g. created on another dataset list, which had the variable
      res <- add_subgroup(list(old = two_category_subgroup("MISSING")), range_json("AGE", 0, 30))
      expect_identical(res[["subgroups"]], c("old", "new"))
      expect_identical(res[["notifications"]], character(0))
    }
  )

  test_that(
    "a subgroup can be added while an existing one is named like a column of the current data" |>
      vdoc[["add_spec"]](specs$SUBGROUPS$SUBGROUP_CREATION),
    {
      res <- add_subgroup(list(SEX = two_category_subgroup("AGE")), range_json("AGE", 0, 30))
      expect_identical(res[["subgroups"]], c("SEX", "new"))
    }
  )

  test_that(
    "a subgroup that cannot be applied is refused with its own error" |>
      vdoc[["add_spec"]](specs$SUBGROUPS$SUBGROUP_CREATION),
    {
      # The filter of the new subgroup is on a variable the data does not have
      res <- add_subgroup(list(old = two_category_subgroup("AGE")), range_json("MISSING", 0, 30))
      expect_identical(res[["subgroups"]], "old")
      expect_length(res[["notifications"]], 1)
      expect_match(res[["notifications"]], "does not contain col `MISSING`", fixed = TRUE)
    }
  )

  test_that(
    "adding a subgroup before the filter sends its state notifies that the filter is not ready" |>
      vdoc[["add_spec"]](specs$SUBGROUPS$SUBGROUP_CREATION),
    {
      res <- add_subgroup(list(), subgroup_filter_json = "")
      expect_length(res[["subgroups"]], 0)
      expect_identical(res[["notifications"]], "Filter is not ready")
    }
  )

  test_that(
    "the warnings of a bookmarked subgroup filter that cannot be loaded name the subgroup filter's id" |>
      vdoc[["add_spec"]](specs$SUBGROUPS$SUBGROUP_CREATION),
    {
      notifications <- character(0)
      testthat::local_mocked_bindings(
        showNotification = function(ui, ...) notifications <<- c(notifications, format(ui)),
        .package = "shiny"
      )
      bad_state <- range_json("MISSING", 0, 30)
      # Not `restored_session()`, which namespaces the ids under the root session, unlike a module under `testServer()`
      bookmark <- list(
        `sg-filter-filter_state_json_input` = bad_state,
        `sg-filter-saved_filter_state_json_msg_input` = list(old = bad_state)
      )
      session <- shiny::MockShinySession$new()
      session$restoreContext <- list(asList = function() list(input = bookmark, values = list()))
      args <- list(
        id = "sg",
        dataset_list = dataset_list,
        subgroups = list(),
        incorrect_subgroups = character(0),
        subject_filter_dataset_name = "adsl",
        filter_key_var = "USUBJID"
      )
      shiny::testServer(mod_subgroup_server, args = args, session = session, {})
      expect_length(notifications, 1)
      expect_match(notifications, "[sg-filter] The bookmarked filter was not loaded.", fixed = TRUE)
      # Saved filters that do not apply are kept, the filter shows them disabled
      expect_no_match(notifications, "`old`", fixed = TRUE)
    }
  )

  test_that(
    "the ODG document applies the subgroups the app applied, and leaves out with a warning those it could not" |>
      vdoc[["add_spec"]](specs$SUBGROUPS$SUBGROUP_BOOKMARKABLE),
    {
      apply_in_document <- function(subgroups, incorrect_subgroups, data = dataset_list) {
        odg_apply_subgroups(data, "adsl", "USUBJID", subgroups, incorrect_subgroups)
      }

      # Skipped in the app: left out with a warning
      subgroups <- list(young = two_category_subgroup("AGE"), lost = two_category_subgroup("MISSING"))
      expect_warning(
        res <- apply_in_document(subgroups, incorrect_subgroups = "lost"),
        "Subgroup `lost` is left out, as the app could not apply it",
        fixed = TRUE
      )
      expect_true("young" %in% names(res[["adsl"]]))
      expect_false("lost" %in% names(res[["adsl"]]))

      # Skipped in the app, applicable to the data of the document: still left out, the data must match the app
      subgroups <- list(young = two_category_subgroup("AGE"), lost = two_category_subgroup("AGE"))
      expect_warning(res <- apply_in_document(subgroups, incorrect_subgroups = "lost"), "`lost` is left out")
      expect_false("lost" %in% names(res[["adsl"]]))

      # Applied in the app, not applicable to the data of the document: stops
      data_without_age <- dataset_list
      data_without_age[["adsl"]][["AGE"]] <- NULL
      expect_error(
        apply_in_document(list(young = two_category_subgroup("AGE")), character(0), data = data_without_age),
        "Subgroups applied in the app cannot be applied"
      )
    }
  )
})
