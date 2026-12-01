local({
  set_subgroup_filter <- function(app, filter_id, dataset_name, var_name, filter_values) {
    clear_all_selector <- sprintf("#%s dv-filter-clear-all-button", filter_id)
    app$click(selector = clear_all_selector)

    selector <- sprintf(
      "#%s dv-filter-dataset-filter[data-dataset-name='%s'] div.dv-dataset-filter-header button",
      filter_id,
      dataset_name
    )
    app$click(selector = selector)
    app$wait_for_idle()

    click_js <- sprintf(
      r"--{
      let options_spans = document.querySelectorAll(".inner.show span.text");
      let option_element = [...options_spans].filter(el => el.textContent.includes("%s"));
      option_element[0].click();
      document.querySelector("body").click() // Close menu by clicking out
      }--",
      var_name
    )
    app$run_js(click_js)
    app$wait_for_idle()

    input_selector <- sprintf(
      "#%s dv-filter-dataset-filter[data-dataset-name='%s'] dv-filter-variable-filter[data-variable='%s'] select[filter_value]",
      filter_id,
      dataset_name,
      var_name
    )

    values <- paste(sprintf("'%s'", filter_values), collapse = ",")

    set_js <- sprintf(
      r"--{
            let select_el = document.querySelector("%s");
            $(select_el).selectpicker('val', [%s]);
            $(select_el).trigger("changed.bs.select");
            }--",
      input_selector,
      values
    )

    app$run_js(set_js)
    app$wait_for_idle()
  }

  get_unfiltered_dataset_from_afmm <- function(app) {
    afmm <- app$get_value(export = "afmm-afmm")
    shiny::isolate(afmm[["unfiltered_dataset_list"]]())
  }

  prepare_subgroup <- function(app, subgroup) {
    app$click(selector = "a[data-value='Subgroup']")
    app$wait_for_idle()

    app$set_inputs(`subgroup-subgroup_name` = subgroup[["name"]])
    app$set_inputs(`subgroup-subgroup_label` = subgroup[["label"]])

    cat_num <- app$get_value(input = "subgroup-subgroup_cat_num")
    if (cat_num != as.character(length(subgroup[["categories"]]))) {
      app$set_inputs(`subgroup-subgroup_cat_num` = as.character(length(subgroup[["categories"]])))
      app$wait_for_idle()
    }

    cat_num <- length(subgroup[["categories"]])

    get_assign_selector <- function(x) {
      sprintf(
        '#subgroup-subgroup_cat_container > div:nth-child(%d) > div > button[title="Assign filtered subjects"]',
        x
      )
    }

    for (idx in seq_len(cat_num - 1)) {
      curr_cat <- subgroup[["categories"]][[idx]]
      args <- stats::setNames(
        list(curr_cat[["label"]]),
        c(sprintf("subgroup-label_%d", idx))
      )
      do.call(app$set_inputs, args)
      app$wait_for_idle()
      set_subgroup_filter(
        app,
        "subgroup-filter",
        subgroup[["dataset"]],
        curr_cat[["filter"]][["var"]],
        curr_cat[["filter"]][["val"]]
      )
      app$wait_for_idle()

      if (cat_num > 2) {
        app$click(selector = get_assign_selector(idx))
        app$wait_for_idle()
      }
    }

    app$set_inputs(`subgroup-label_others` = subgroup[["categories"]][[length(subgroup[["categories"]])]][["label"]])
    app$wait_for_idle()
  }

  # Applying the subgroups bookmarks the app with them, the session opened from that bookmark has them
  apply_subgroups_and_open <- function(app) {
    app$run_js("[...document.querySelectorAll('button')].find(el => el.textContent.trim() === 'Apply changes').click()")
    app$wait_for_idle()
    applied_app <- ..open_bookmark_dialog(app)
    withr::defer(applied_app$stop(), envir = parent.frame())
    applied_app
  }

  # The session opened from the bookmark that picking `dataset_list_name` offers
  switch_dataset_list_and_open <- function(app, dataset_list_name) {
    app$set_inputs(!!ID$DATASET_LIST_SELECTOR := dataset_list_name)
    app$wait_for_idle()
    switched_app <- ..open_bookmark_dialog(app)
    withr::defer(switched_app$stop(), envir = parent.frame())
    switched_app
  }

  get_exported_values <- function(app, dataset_name) {
    subgroups <- shiny::isolate(app$get_value(export = "subgroup-subgroups")())

    afmm <- app$get_value(export = "afmm-afmm")
    unfiltered_dataset_list <- shiny::isolate(afmm[["unfiltered_dataset_list"]]())
    relevant_dataset <- unfiltered_dataset_list[[dataset_name]]

    return(
      list(subgroups = subgroups, dataset = relevant_dataset)
    )
  }

  root_app <- start_app_driver(
    {
      date13 <- lubridate::ymd_hms("2021-01-13 00:00:00")
      date14 <- lubridate::ymd_hms("2021-01-14 00:00:00")

      add_date <- function(dataset_list, date) {
        purrr::map2(
          dataset_list,
          date,
          function(.x, .y) {
            attr(.x, "meta") <- list(mtime = .y)
            .x
          }
        )
      }

      datasets <- list(
        list1 = list(
          dataset1 = data.frame(
            var1 = c("a1", "b1", "c1"),
            var2 = c("d2", "e2", "f2")
          ),
          dataset2 = data.frame(
            var1 = c("a2", "b2", "c2"),
            var2 = c("d2", "e2", "f2")
          )
        ) |>
          add_date(date13),
        list2 = list(
          dataset1 = data.frame(
            var1 = c("a1", "b1", "c1")
          ),
          dataset2 = data.frame(
            var1 = c("a2", "b2", "c2"),
            var2 = c("d2", "e2", "f2")
          )
        ) |>
          add_date(date13)
      )

      app <- dv.manager::run_app(
        data = datasets,
        module_list = list(
          afmm = mod_afmm_export("afmm")
        ),
        enable_subgroup = TRUE,
        filter_dataset_name = "dataset1",
        filter_key = "var1"
      )

      app
    }
  )

  if (is.null(root_app)) {
    # `start_app_driver()` starts no app when the shiny tests are skipped
    skip_if_not_running_shiny_tests()
    stop("App could not be initialized")
  }

  test_that(
    "User can create a 2-category subgroup" |>
      vdoc[["add_spec"]](specs$SUBGROUPS$SUBGROUP_CREATION),
    {
      skip_if_not_running_shiny_tests()

      app <- shinytest2::AppDriver$new(
        root_app$get_url()
      )
      subgroup <- list(
        name = "group",
        label = "label",
        dataset = "dataset1",
        categories = list(
          list(
            label = "label1",
            filter = list(
              var = "var1",
              val = c("a1", "b1")
            )
          ),
          list(
            label = "excluded",
            filter = list(
              var = "var1",
              val = c("c1")
            )
          )
        )
      )

      prepare_subgroup(app, subgroup)

      app$click(selector = "#subgroup-add_subgroup")
      app$wait_for_idle()
      applied_app <- apply_subgroups_and_open(app)

      exported <- get_exported_values(applied_app, subgroup[["dataset"]])
      dataset <- exported[["dataset"]]

      expect_true(subgroup[["name"]] %in% names(dataset))
      expect_identical(attr(dataset[[subgroup[["name"]]]], "label"), subgroup[["label"]])

      subgroup_var <- dataset[[subgroup[["name"]]]]
      expect_identical(
        unique(as.character(subgroup_var[subgroup_var == subgroup[["categories"]][[1]][["label"]]])),
        subgroup[["categories"]][[1]][["label"]]
      )

      expect_identical(
        unique(as.character(subgroup_var[subgroup_var == subgroup[["categories"]][[2]][["label"]]])),
        subgroup[["categories"]][[2]][["label"]]
      )
    }
  )

  test_that(
    "User can create a 3-category subgroup with non-overlapping filters" |>
      vdoc[["add_spec"]](specs$SUBGROUPS$SUBGROUP_CREATION),
    {
      skip_if_not_running_shiny_tests()

      app <- shinytest2::AppDriver$new(
        root_app$get_url()
      )

      subgroup <- list(
        name = "group_3cat",
        label = "Three Category Group",
        dataset = "dataset1",
        categories = list(
          list(
            label = "Category A",
            filter = list(var = "var1", val = c("a1"))
          ),
          list(
            label = "Category B",
            filter = list(var = "var1", val = c("b1"))
          ),
          list(
            label = "Others",
            filter = list(var = "var1", val = c("c1"))
          )
        )
      )

      prepare_subgroup(app, subgroup)

      app$click(selector = "#subgroup-add_subgroup")
      app$wait_for_idle()
      applied_app <- apply_subgroups_and_open(app)

      exported <- get_exported_values(applied_app, subgroup[["dataset"]])
      dataset <- exported[["dataset"]]

      expect_true(subgroup[["name"]] %in% names(dataset))
      expect_identical(attr(dataset[[subgroup[["name"]]]], "label"), subgroup[["label"]])

      subgroup_var <- dataset[[subgroup[["name"]]]]
      expect_identical(
        unique(as.character(subgroup_var[subgroup_var == subgroup[["categories"]][[1]][["label"]]])),
        subgroup[["categories"]][[1]][["label"]]
      )
      expect_identical(
        unique(as.character(subgroup_var[subgroup_var == subgroup[["categories"]][[2]][["label"]]])),
        subgroup[["categories"]][[2]][["label"]]
      )
      expect_identical(
        unique(as.character(subgroup_var[subgroup_var == subgroup[["categories"]][[3]][["label"]]])),
        subgroup[["categories"]][[3]][["label"]]
      )
    }
  )

  test_that(
    "Overlapping categories show conflict indicators" |>
      vdoc[["add_spec"]](specs$SUBGROUPS$SUBGROUP_CREATION),
    {
      skip_if_not_running_shiny_tests()

      app <- shinytest2::AppDriver$new(
        root_app$get_url()
      )

      subgroup <- list(
        name = "group_conflict",
        label = "Conflicting Group",
        dataset = "dataset1",
        categories = list(
          list(
            label = "Category A",
            filter = list(var = "var1", val = c("a1", "b1"))
          ),
          list(
            label = "Category B",
            filter = list(var = "var1", val = c("b1", "c1"))
          ),
          list(
            label = "Others"
          )
        )
      )

      prepare_subgroup(app, subgroup)

      conflict_icon <- app$get_html(selector = "#subgroup-subgroup_cat_container .fa-circle-xmark")
      expect_true(length(conflict_icon) > 0 && !anyNA(conflict_icon))
    }
  )

  test_that(
    "Subgroup with invalid name is rejected" |>
      vdoc[["add_spec"]](specs$SUBGROUPS$SUBGROUP_CREATION),
    {
      skip_if_not_running_shiny_tests()

      app <- shinytest2::AppDriver$new(
        root_app$get_url()
      )

      subgroup <- list(
        name = "invalid name!",
        label = "Test Label",
        dataset = "dataset1",
        categories = list(
          list(
            label = "Included",
            filter = list(var = "var1", val = c("a1", "b1"))
          ),
          list(
            label = "Excluded"
          )
        )
      )

      prepare_subgroup(app, subgroup)

      app$click(selector = "#subgroup-add_subgroup")
      app$wait_for_idle()

      exported <- get_exported_values(app, subgroup[["dataset"]])

      expect_false(subgroup[["name"]] %in% names(exported[["subgroups"]]))
      expect_false(subgroup[["name"]] %in% names(exported[["dataset"]]))

      app$set_inputs(`subgroup-subgroup_name` = "")

      app$click(selector = "#subgroup-add_subgroup")
      app$wait_for_idle()

      exported <- get_exported_values(app, subgroup[["dataset"]])
      expect_equal(length(exported[["subgroups"]]), 0)
      expect_false("" %in% names(exported[["dataset"]]))
    }
  )

  test_that(
    "Subgroup with duplicate labels is not applied" |>
      vdoc[["add_spec"]](specs$SUBGROUPS$SUBGROUP_CREATION),
    {
      skip_if_not_running_shiny_tests()

      app <- shinytest2::AppDriver$new(
        root_app$get_url()
      )

      subgroup <- list(
        name = "group_dup_labels",
        label = "Duplicate Labels Test",
        dataset = "dataset1",
        categories = list(
          list(
            label = "Same Label",
            filter = list(var = "var1", val = c("a1", "b1"))
          ),
          list(
            label = "Same Label",
            filter = list(var = "var1", val = c("c1"))
          )
        )
      )

      prepare_subgroup(app, subgroup)

      app$click(selector = "#subgroup-add_subgroup")
      app$wait_for_idle()

      exported <- get_exported_values(app, subgroup[["dataset"]])

      expect_false(subgroup[["name"]] %in% names(exported[["dataset"]]))
    }
  )

  test_that(
    "Subgroup name colliding with existing column is rejected" |>
      vdoc[["add_spec"]](specs$SUBGROUPS$SUBGROUP_CREATION),
    {
      skip_if_not_running_shiny_tests()

      app <- shinytest2::AppDriver$new(
        root_app$get_url()
      )

      subgroup <- list(
        name = "var1",
        label = "Collision Test",
        dataset = "dataset1",
        categories = list(
          list(
            label = "Included",
            filter = list(var = "var1", val = c("a1", "b1"))
          ),
          list(
            label = "Excluded"
          )
        )
      )

      prepare_subgroup(app, subgroup)

      app$click(selector = "#subgroup-add_subgroup")
      app$wait_for_idle()

      exported <- get_exported_values(app, subgroup[["dataset"]])

      expect_false(subgroup[["name"]] %in% names(exported[["subgroups"]]))

      expect_true(all(exported[["dataset"]][[subgroup[["name"]]]] %in% c("a1", "b1", "c1")))
    }
  )

  test_that(
    "subgroups can be bookmarked and restored" |>
      vdoc[["add_spec"]](c(specs$SUBGROUPS$SUBGROUP_BOOKMARKABLE)),
    {
      app <- shinytest2::AppDriver$new(root_app$get_url())
      on.exit(app$stop(), add = TRUE, after = FALSE)
      subgroup <- list(
        name = "group",
        label = "label",
        dataset = "dataset1",
        categories = list(
          list(
            label = "label1",
            filter = list(
              var = "var1",
              val = c("a1", "b1")
            )
          ),
          list(
            label = "excluded",
            filter = list(
              var = "var1",
              val = c("c1")
            )
          )
        )
      )

      prepare_subgroup(app, subgroup)

      app$click(selector = "#subgroup-add_subgroup")
      app$wait_for_idle()
      bookmark_app <- apply_subgroups_and_open(app)

      bmk_exported <- get_exported_values(bookmark_app, subgroup[["dataset"]])
      bmk_dataset <- bmk_exported[["dataset"]]

      expect_true(subgroup[["name"]] %in% names(bmk_dataset))
      expect_identical(names(bmk_exported[["subgroups"]]), subgroup[["name"]])
    }
  )

  test_that(
    "subgroups are applied on dataset switch" |>
      vdoc[["add_spec"]](c(specs$SUBGROUPS$SUBGROUP_CREATION)),
    {
      app <- shinytest2::AppDriver$new(root_app$get_url())
      on.exit(app$stop(), add = TRUE, after = FALSE)
      subgroup <- list(
        name = "group",
        label = "label",
        dataset = "dataset1",
        categories = list(
          list(
            label = "label1",
            filter = list(
              var = "var1",
              val = c("a1")
            )
          ),
          list(
            label = "excluded",
            filter = list(
              var = "var1",
              val = c("b1", "c1")
            )
          )
        )
      )

      prepare_subgroup(app, subgroup)

      app$click(selector = "#subgroup-add_subgroup")
      app$wait_for_idle()
      applied_app <- apply_subgroups_and_open(app)
      list2_app <- switch_dataset_list_and_open(applied_app, "list2")

      exported <- get_exported_values(list2_app, subgroup[["dataset"]])
      dataset <- exported[["dataset"]]
      expect_true(subgroup[["name"]] %in% names(dataset))
    }
  )

  test_that(
    "subgroups are excluded when the filter cannot be applied" |>
      vdoc[["add_spec"]](c(specs$SUBGROUPS$SUBGROUP_CREATION)),
    {
      app <- shinytest2::AppDriver$new(root_app$get_url())
      on.exit(app$stop(), add = TRUE, after = FALSE)
      subgroup <- list(
        name = "group",
        label = "label",
        dataset = "dataset1",
        categories = list(
          list(
            label = "label1",
            filter = list(
              var = "var2",
              val = c("d2")
            )
          ),
          list(
            label = "excluded",
            filter = list(
              var = "var2",
              val = c("e2", "f2")
            )
          )
        )
      )

      prepare_subgroup(app, subgroup)

      app$click(selector = "#subgroup-add_subgroup")
      app$wait_for_idle()
      applied_app <- apply_subgroups_and_open(app)
      # `var2` is not in the `dataset1` of `list2`
      list2_app <- switch_dataset_list_and_open(applied_app, "list2")

      exported <- get_exported_values(list2_app, subgroup[["dataset"]])
      dataset <- exported[["dataset"]]
      expect_false(subgroup[["name"]] %in% names(dataset))

      # The pills render once the subgroup tab is open
      list2_app$click(selector = "a[data-value='Subgroup']")
      list2_app$wait_for_idle()
      expect_match(list2_app$get_html("#subgroup-subgroups > div > span"), "bg-danger", fixed = TRUE)
    }
  )

  # test dataset switching works fine
  # test dataset switching and restarting the app with one less variable
  # check that data-value = "subgroup" returns several html items
})
