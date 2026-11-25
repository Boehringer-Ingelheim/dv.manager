app_server <- function(input = NULL, output = NULL, session = NULL) {
  opts <- list(
    "afmm_static" = get_config("afmm_static"),
    "module_info" = get_config("module_info"),
    "filter_dataset_name" = get_config("filter_dataset_name"),
    "filter_key" = get_config("filter_key"),
    "startup_msg" = get_config("startup_msg"),
    "reload_period" = get_config("reload_period"),
    "filter_info" = get_config("filter_info"),
    "enable_subgroup" = get_config("subgroup")[["enable"]],
    "enable_odg" = get_config("odg")[["enable"]]
  )

  app_server_(input, output, session, opts)
}

app_server_module <- function(id) {
  opts <- list(
    "afmm_static" = get_config("afmm_static"),
    "module_info" = get_config("module_info"),
    "filter_dataset_name" = get_config("filter_dataset_name"),
    "filter_key" = get_config("filter_key"),
    "startup_msg" = get_config("startup_msg"),
    "reload_period" = get_config("reload_period"),
    "filter_info" = get_config("filter_info"),
    "enable_subgroup" = get_config("subgroup")[["enable"]],
    "enable_odg" = get_config("odg")[["enable"]]
  )
  shiny::moduleServer(id = id, module = function(input, output, session) app_server_(input, output, session, opts))
}

app_server_ <- function(input, output, session, opts) {
  ns <- session[["ns"]]

  ..t$add_period("app_server_", TRUE)
  on.exit(..t$add_period("app_server_", FALSE), add = TRUE)

  # Inject tools available for the rest of modules
  session$userData$manager_utils <- list(
    switch_tab = function(selected) {
      .Defunct(
        "affm[[\"utils\"]][[\"switch_function\"]]",
        msg = "Switch function has been moved to the list of arguments passed to the module"
      )
      session$sendCustomMessage("set_active_tab", list(tab_id = selected))
    }
  )

  afmm_static <- opts[["afmm_static"]]
  dataset_lists <- afmm_static[["data"]]
  module_names <- afmm_static[["module_names"]]

  module_server <- opts[["module_info"]][["server"]]
  module_meta <- opts[["module_info"]][["meta"]]
  module_hierarchy_list <- opts[["module_info"]][["hierarchy"]]

  subject_filter_dataset_name <- opts[["filter_dataset_name"]]
  filter_key_var <- opts[["filter_key"]]
  startup_msg <- opts[["startup_msg"]]
  reload_period <- opts[["reload_period"]]
  filter_info <- opts[["filter_info"]]
  enable_subgroup <- opts[["enable_subgroup"]]

  public_odg_ids <- do.call(poc, unclass(ODG$VARNAME)[!endsWith(names(ODG$VARNAME), "_")])
  afmm_static[["odg"]] <- list(
    id = public_odg_ids
  )

  ######################################

  # Check if dataset must be reloaded in the next session
  check_data_reload(reload_period)

  if (!is.null(startup_msg)) {
    shiny::showModal(startup_msg)
  }

  log_inform(sprintf("Filtering key: %s", filter_key_var))

  url_parameters <- shiny::reactiveVal()

  shiny::observe({
    url_parameters(shiny::parseQueryString(session$clientData$url_search))
    if (!is.null(url_parameters()[["data_name"]])) {
      shiny::updateSelectizeInput(inputId = "selector", selected = url_parameters()[["data_name"]])
    }
  })

  selected_dataset_list <- sm_mr(
    {
      dataset_list_name <- input[[ID$DATASET_LIST_SELECTOR]]
      shiny::req(checkmate::test_string(dataset_list_name, min.chars = 1))
      ..t$add_period("selected_dataset_list", TRUE)
      on.exit(..t$add_period("selected_dataset_list", FALSE))
      assert(dataset_list_name %in% names(dataset_lists))

      if (is.function(dataset_lists[[dataset_list_name]])) {
        d <- dataset_lists[[dataset_list_name]]()
      } else {
        d <- dataset_lists[[dataset_list_name]]
      }

      df <- dv.manager::add_date_range(d)
      attr(df, "dataset_list_name") <- dataset_list_name
      df
    },
    varname = ODG$VARNAME$SELECTED_DATASET_LIST
  )

  if (enable_subgroup) {
    subgroups <- mod_subgroup_server(
      ID$SUBGROUP,
      selected_dataset_list,
      subject_filter_dataset_name,
      filter_key_var
    )
  } else {
    subgroups <- list(
      set_incorrect_subgroups = function(...) {},
      subgroups = shiny::reactive(list())
    )
  }

  unfiltered_dataset_list_ <- sm_mr2(
    {
      ..t$add_period("unfiltered_dataset_list_", TRUE)
      on.exit(..t$add_period("unfiltered_dataset_list_", FALSE))

      res_apply_subgroups <- sm_me(
        {
          dv.manager::apply_subgroups(
            ..(selected_dataset_list()),
            ..(subject_filter_dataset_name),
            ..(filter_key_var),
            subgroups = ..(subgroups[["subgroups"]]())
          )
        },
        bindToReturn = TRUE
      )

      res_apply_subgroups
    },
    inline = TRUE,
    varname = ODG$VARNAME$UNFILTERED_DATASET_LIST_
  )

  unfiltered_dataset_list <- sm_mr2(
    {
      ..t$add_period("unfiltered_dataset_list", TRUE)
      on.exit(..t$add_period("unfiltered_dataset_list", FALSE))

      for (error in unfiltered_dataset_list_()[["error_list"]]$get_messages()) {
        shiny::showNotification(error, type = "warning")
      }
      app_incorrect_subgroups <- unfiltered_dataset_list_()[["result"]][["incorrect_subgroups"]]
      subgroups[["set_incorrect_subgroups"]](app_incorrect_subgroups)

      sm_me(
        {
          res_apply_subgroups <- ..(unfiltered_dataset_list_())
          # ODG: only met in the document, the app leaves incorrect subgroups out with a warning, which
          # `app_incorrect_subgroups` records. The document reloads the data with `load_fn`, which may return
          # different data than the app holds, so other subgroups may fail
          incorrect_in_app <- ..(app_incorrect_subgroups)
          incorrect_in_document <- res_apply_subgroups[["result"]][["incorrect_subgroups"]]
          if (!setequal(incorrect_in_document, incorrect_in_app)) {
            stop(paste(
              "The subgroups cannot be applied as in the app to the data loaded for this document,",
              "it may differ from the data in the app.",
              sprintf(
                "Subgroups not applied in the app: [%s], in this document: [%s].",
                toString(incorrect_in_app),
                toString(incorrect_in_document)
              ),
              paste(res_apply_subgroups[["error_list"]]$get_messages(), collapse = "; ")
            ))
          }
          res_apply_subgroups[["result"]][["dataset_list"]]
        },
        localize = TRUE
      )
    },
    varname = ODG$VARNAME$UNFILTERED_DATASET_LIST
  )

  unfiltered_dataset_list_with_filter_info_ <- sm_mr2(
    {
      ..t$add_period("unfiltered_dataset_list_with_filter_info_", TRUE)
      on.exit(..t$add_period("unfiltered_dataset_list_with_filter_info_", FALSE))
      # Place reqs here so all elements are synchronized before going forward
      # Consider generation counters (Check current approach)

      res <- sm_me(
        {
          r_unfiltered_dataset_list <- ..(shiny::isolate(unfiltered_dataset_list()))
          r_dataset_list_filter <- ..(dataset_list_filter()) # List that describes the filter no need of solving it in shinymeta
          filter_key_var <- ..(filter_key_var)
          filter_info <- dv.manager::combine_filter_info(dv.manager::get_filter_info(
            r_unfiltered_dataset_list,
            r_dataset_list_filter,
            filter_key_var
          ))

          list(
            unfiltered_dataset_list = r_unfiltered_dataset_list,
            filter_info = filter_info[["result"]][["filter_info"]],
            get_filtered_dataset = dv.manager::get_filtered_dataset,
            error_list = filter_info[["error_list"]],
            dataset_list_filter = r_dataset_list_filter
          )
        },
        localize = TRUE
      )

      res
    },
    inline = TRUE,
    varname = ODG$VARNAME$UNFILTERED_INFO_DATASET_LIST_
  )

  unfiltered_dataset_list_with_filter_info <- sm_mr2(
    {
      ..t$add_period("unfiltered_dataset_list_with_filter_info", TRUE)
      on.exit(..t$add_period("unfiltered_dataset_list_with_filter_info", FALSE))
      # Place reqs here so all elements are synchronized before going forward
      # Consider generation counters (Check current approach)

      shiny::req(
        # Wait until filter info is ready
        !unfiltered_dataset_list_with_filter_info_()[["error_list"]]$any_has_class(FC$ERRORS$FILTER_IS_NA$class) &&
          !unfiltered_dataset_list_with_filter_info_()[["error_list"]]$any_has_class(
            FC$ERRORS$UNFILTERED_DATASET_LIST_NAME_FILTER_DATASET_LIST_NAME_MISMATCH$class
          )
      )

      if (unfiltered_dataset_list_with_filter_info_()[["error_list"]]$any()) {
        msg <- shiny::div(
          shiny::p(paste(unfiltered_dataset_list_with_filter_info_()[["error_list"]]$get_messages(), collapse = "; ")),
          shiny::p("Please select a valid filter or clear current filter to continue")
        )
        shiny::showNotification(msg, type = "error", duration = NULL)
        shiny::req(FALSE)
      }

      res <- sm_me(
        {
          with_filter_info <- ..(unfiltered_dataset_list_with_filter_info_())
          # ODG: only met in the document, the app handles these errors above. The document reloads the data with
          # `load_fn`, which may return different data than the app holds, e.g. without a filtered variable
          if (with_filter_info[["error_list"]]$any()) {
            stop(paste(
              "The filter cannot be applied to the data loaded for this document,",
              "it may differ from the data in the app:",
              paste(with_filter_info[["error_list"]]$get_messages(), collapse = "; ")
            ))
          }
          with_filter_info
        },
        localize = TRUE
      )

      ..t$add_event("received unfiltered_dataset_list_with_filter_info")

      res
    },
    varname = ODG$VARNAME$UNFILTERED_INFO_DATASET_LIST
  )

  filtered_dataset_list <- sm_mr2(
    {
      ..t$add_period("filtered_dataset_list", TRUE)
      on.exit(..t$add_period("filtered_dataset_list", FALSE))
      fd <- sm_me({
        r_unfiltered_dataset_list_with_filter_info <- ..(unfiltered_dataset_list_with_filter_info())

        dv.manager::get_filtered_dataset_list(r_unfiltered_dataset_list_with_filter_info)
      })
      ..t$add_event("received filtered_dataset_list")
      fd
    },
    varname = ODG$VARNAME$FILTERED_DATASET_LIST
  )

  raw_filter <- new_filter_server(
    ID$FILTER,
    unfiltered_dataset_list,
    subject_filter_dataset_name,
    unfiltered_dataset_list_with_filter_info
  )

  dataset_list_filter <- sm_mr(
    dv.manager::r_filter_from_json_filter(..(raw_filter()), "main_server"),
    inline = TRUE,
    varname = ODG$VARNAME$DATASET_FILTER_
  )

  shiny::observeEvent(
    {
      input[[ID$NAV_HEADER]]
      dataset_list_filter() # FIXME: We depend on this because redrawing the filter replaces the elements on the screen and removes the hidden property
      # We don't want to redraw everytime we switch tabs an alternative to this strategy should be found (hovng)
    },
    {
      all_nm <- names(selected_dataset_list())
      current_tab <- input[[ID$NAV_HEADER]]

      exists_current_module <- !is.null(current_tab) && current_tab %in% names(module_names)
      if (exists_current_module) {
        used_ds <- used_datasets[[current_tab]]
      } else {
        used_ds <- NULL
      }

      if (!is.null(used_ds)) {
        used_nm <- intersect(used_datasets[[current_tab]], all_nm)
        unused_nm <- setdiff(all_nm, used_nm)
      } else {
        used_nm <- all_nm
        unused_nm <- character(0)
      }

      unused_nm <- setdiff(unused_nm, subject_filter_dataset_name) # Subject filter is never hid

      session$sendCustomMessage("show_hide_dataset_filters", list(id = ns(ID$FILTER), hidden = unused_nm))
    },
    ignoreNULL = FALSE
  )

  # This mimicks a reactive, by delaying the access to module_output
  # This is required for the modules to be able to read the output of other modules that are not yet declared

  module_output_fn <- function() {
    as_dv_manager_module_output_safe_list(module_output)
  }

  afmm_reactive <- list(
    unfiltered_dataset = shiny::reactive({
      log_warn(
        "(Message for the module developer) afmm[[\"unfiltered_dataset\"]] will be deprecated in future versions. Please replace by afmm[[\"unfiltered_dataset_list\"]]."
      ) # nolintr
      unfiltered_dataset_list()
    }),
    filtered_dataset = shiny::reactive({
      log_warn(
        "(Message for the module developer) afmm[[\"filtered_dataset\"]] will be deprecated in future versions. Please replace by afmm[[\"filtered_dataset_list\"]]."
      ) # nolintr
      filtered_dataset_list()
    }),
    unfiltered_dataset_list = unfiltered_dataset_list,
    filtered_dataset_list = filtered_dataset_list,
    unfiltered_dataset_list_with_filter_info = unfiltered_dataset_list_with_filter_info,
    url_parameters = url_parameters,
    dataset_name = shiny::reactive({
      log_warn(
        "(Message for the module developer) afmm[[\"dataset_name\"]]() will be deprecated in future versions. Please replace by attr(afmm[[\"unfiltered_dataset_list_with_filter_info\"]]()[[\"unfiltered_dataset_list\"]], \"dataset_list_name\")."
      )
      input[[ID$DATASET_LIST_SELECTOR]]
    }),
    dataset_metadata = list(
      name = shiny::reactive({
        log_warn(
          "(Message for the module developer) afmm[[\"dataset_metadata\"]][[\"name\"]]() will be deprecated in future versions. Please replace by attr(afmm[[\"unfiltered_dataset_list_with_filter_info\"]]()[[\"unfiltered_dataset_list\"]], \"dataset_list_name\")."
        ) # nolintr
        attr(unfiltered_dataset_list(), "dataset_list_name")
      }),
      date_range = shiny::reactive({
        "(Message for the module developer) afmm[[\"dataset_metadata\"]][[\"date_range\"]] will be deprecated in future versions. Please replace by attr(afmm[[\"unfiltered_dataset_list_with_filter_info\"]]()[[\"unfiltered_dataset_list\"]], \"date_range\")."
        attr(unfiltered_dataset_list(), "date_range")
      })
    ),
    module_output = module_output_fn,
    utils = list(
      switch2 = function(selected) {
        .Defunct(
          "switch2mod",
          "switch2 is no longer available. Please check the documentation in switch2mod as it no longer accepts module names, but module ids." # nolint
        )
        if (!checkmate::test_string(selected, min.chars = 1)) {
          log_warn("selected must be a non-empty string")
          return(NULL)
        }

        if (!checkmate::test_string(selected, min.chars = 1)) {
          log_warn("selected must be a non-empty string")
          return(NULL)
        }

        if (!selected %in% module_names) {
          log_warn(
            paste0("\"", selected, "\"", " is not a module name. switch does not support switching to nested tabs")
          )
          return(NULL)
        }

        shiny::updateTabsetPanel(session, "__tabset_0__", names(module_names)[module_names == selected])
      },
      switch2mod = function(selected) {
        if (!checkmate::test_string(selected, min.chars = 1)) {
          log_warn("selected must be a non-empty string")
          return(NULL)
        }

        if (!selected %in% names(module_hierarchy_list)) {
          log_warn("selected must be a module id")
          return(NULL)
        }
        session$sendCustomMessage("set_active_tab", list(id = session[["ns"]](ID$NAV_HEADER), tab_id = selected))
      }
    ),
    filter_metadata = list(
      output = shiny::reactive({
        log_warn(
          "You are using afmm[['filter_metadata']][['output']]. This is not a public element and it may disappear or be modified without notice"
        )
        dataset_list_filter()
      })
    )
  )

  afmm <- c(
    afmm_static,
    afmm_reactive
  )

  used_datasets <- list()
  module_output <- list()

  for (idx in seq_along(module_server)) {
    fn <- module_server[[idx]]
    id <- names(module_server)[[idx]]

    ..t$add_period(id, TRUE)

    assert(is.character(id), "id must be a character")
    assert(is.function(fn), "fn must be a function")

    module_output[[id]] <- fn(afmm)
    used_datasets[[id]] <- module_meta[[id]][["dataset_info"]][["all"]]
    ..t$add_period(id, FALSE)
  }

  if (length(dataset_lists) > 0) {
    # Not a fan of priorities, but this should run first thing whenever there is a new value in the selector
    shiny::observeEvent(
      input[[ID$DATASET_LIST_SELECTOR]],
      session[["sendCustomMessage"]]("dv_manager_show_overlay", list(message = "Loading dataset")),
      priority = 1000
    )
    # Once everything data is ready we wait until all modules have been processed. Onflushed runs once all observers and
    # outputs are finished.
    # This also fires on every filter change, update (not show) so the overlay only appears while loading a dataset list
    shiny::observeEvent(unfiltered_dataset_list_with_filter_info(), {
      session[["sendCustomMessage"]]("dv_manager_update_overlay_if_visible", list(message = "Setting up modules"))
      session[["onFlushed"]](function() session[["sendCustomMessage"]]("dv_manager_hide_overlay", list()), once = TRUE)
    })
  } else {
    session[["sendCustomMessage"]]("dv_manager_hide_overlay", list())
  }

  # Dataset name and date

  output$dataset_name <- shiny::renderText({
    paste0("Dataset name: ", input[[ID$DATASET_LIST_SELECTOR]])
  })

  date_range <- sm_mr(
    {
      dr <- attr(..(unfiltered_dataset_list()), "date_range")

      if (!any(is.na(dr))) {
        dr <- format(dr, "%Y-%b-%d (%Z)")
        if (dr[1] != dr[2]) {
          date_string <- sprintf("%s - %s", dr[1], dr[2])
        } else {
          date_string <- dr[1]
        }
      } else {
        date_string <- "Date unavailable"
      }
      date_string
    },
    varname = ODG$VARNAME$DATE_RANGE_,
    localize = TRUE
  )

  output[["dataset_date"]] <- shiny::renderText({
    paste0("Dataset date: ", date_range())
  })

  #### Options modal

  shiny::observeEvent(input$open_options_modal, {
    shiny::showModal(create_info_modal(session = session, input = input, ns = ns))
  })

  ### ODG
  if (isTRUE(opts[["enable_odg"]])) {
    local({
      filter_odg <- sm_mr2(
        {
          shiny::req(unfiltered_dataset_list_with_filter_info())

          sm_me({
            dv.manager::txt_tree_from_filter_info(
              ..(unfiltered_dataset_list_with_filter_info())
            )
          })
        },
        varname = ODG$VARNAME$FILTER_TXT_TREE_
      )

      # Flatten ODG elements and set defaults for missing entries
      odg_elements <- local({
        res <- list()
        for (idx in seq_along(module_output)) {
          mo <- module_output[[idx]]

          if ("to_odg" %in% names(mo)) {
            module_odg_elements <- mo[["to_odg"]]
            module_id <- names(module_output)[[idx]]
            module_name <- module_names[[module_id]]

            if (!checkmate::test_named(module_odg_elements, type = "unique")) {
              stop(sprintf("ODG elements for module %s are not named or names are not unique", module_id))
            }

            for (jdx in seq_along(module_odg_elements)) {
              current_element_list_nm <- names(module_odg_elements)[[jdx]]
              current_element <- module_odg_elements[[jdx]]

              first_module_element <- jdx == 1
              current_element[["label"]] <- current_element[["label"]] %||% current_element_list_nm
              current_element[["info"]] <- current_element[["info"]] %||% current_element[["label"]]
              current_element[["id"]] <- paste0(module_id, "-", current_element_list_nm)
              current_element[["is_first_module_element"]] <- first_module_element
              current_element[["module_name"]] <- module_name
              current_element[["module_id"]] <- module_id
              # See "Chunk labels" in vignette("odg")
              current_element[["chunk_label"]] <- gsub("[^A-Za-z0-9_-]", "_", current_element[["id"]])
              # Fails on repeated ids too (module `a-b` with element `c`, module `a` with element `b-c`), which would
              # otherwise silently replace each other in `res`
              clash <- Find(function(el) identical(el[["chunk_label"]], current_element[["chunk_label"]]), res)
              if (!is.null(clash)) {
                stop(sprintf(
                  paste(
                    "ODG elements `%s` (module `%s`) and `%s` (module `%s`) share the chunk label `%s`,",
                    "rename one of them"
                  ),
                  clash[["id"]],
                  clash[["module_id"]],
                  current_element[["id"]],
                  module_id,
                  current_element[["chunk_label"]]
                ))
              }
              res[[current_element[["id"]]]] <- current_element
            }
          }
        }

        res
      })

      shiny::observeEvent(input[[ODG$ID$ODG_MENU_SELECTION]], {
        # switches are per module, so one event toggles every output of that module
        selection <- input[[ODG$ID$ODG_MENU_SELECTION]]
        module_element_ids <- names(odg_elements)[
          vapply(odg_elements, function(el) el[["module_id"]] == selection[["id"]], logical(1))
        ]
        is_output_selected_for_odg[module_element_ids] <<- selection[["value"]]
        log_inform(
          paste(
            "Selected outputs for ODG",
            paste(names(is_output_selected_for_odg), is_output_selected_for_odg, collapse = ", ")
          )
        )
      })

      is_output_selected_for_odg <- NULL # TODO replace by reactiveValue so it can be used in the testServer?
      shiny::observeEvent(input[[ODG$ID$ODG_CODE_MENU]], {
        load_fn <- attr(selected_dataset_list(), "load_fn")
        # Only its body goes into the document, see vignette("odg")
        if (!checkmate::test_function(load_fn, nargs = 0)) {
          dataset_list_name <- attr(selected_dataset_list(), "dataset_list_name")
          user_msg <- sprintf(
            "Current dataset list `%s` is not configured for generating output documentation.",
            dataset_list_name
          )
          dev_msg <- sprintf(
            "Generating output documentation not possible for `%s`. %s",
            dataset_list_name,
            if (is.null(load_fn)) "No `load_fn` attribute found." else "`load_fn` must be a function without arguments."
          )
          log_warn(dev_msg)
          shiny::showNotification(user_msg, type = "error")
          shiny::req(FALSE)
        }

        # every ODG output is listed, but only those in the tab in view start out selected
        x <- build_odg_modal_ui(
          odg_elements,
          ns,
          selected_tab = input[[ID$NAV_HEADER]],
          file_name = input[[ODG$ID$FILE_NAME]] %||% ""
        )
        is_output_selected_for_odg <<- x[["selected"]]

        log_inform(
          paste(
            "Selected outputs for ODG by default",
            paste(names(is_output_selected_for_odg), is_output_selected_for_odg, collapse = ", ")
          )
        )

        shiny::showModal(x[["modal_dialog"]])
      })

      # FIXME: Possible but unlikely race, the menu inputs travel over the websocket, the download is a separate HTTP
      # request, so a download started right after a change can still read the previous filename.
      # A possible fix is to have a button that generates the zip and a download button activated
      # after the generation that downloads the file. It may be better also as any error can be shown
      # in the app.

      output[[ODG$ID$ODG_CODE]] <- shiny::downloadHandler(
        filename = function() paste0(sanitize_odg_file_name(input[[ODG$ID$FILE_NAME]]), ".zip"),
        content = function(absolute_zip_path) {
          # Whatever fails here leaves no file to download, and the browser only reports a failed download
          tryCatch(
            shiny::withProgress(message = "Generating output documentation", expr = {
              output_format <- input[[ODG$ID$OUTPUT_FORMAT]]
              document_name <- sanitize_odg_file_name(input[[ODG$ID$FILE_NAME]])

              # The ODG menu already refuses to open for such a `load_fn`, the download does not rely on it
              load_fn <- attr(selected_dataset_list(), "load_fn")
              if (!checkmate::test_function(load_fn, nargs = 0)) {
                stop(sprintf(
                  "`load_fn` of dataset list `%s` must be a function without arguments",
                  attr(selected_dataset_list(), "dataset_list_name")
                ))
              }

              ec <- shiny::isolate({
                .ec <- shinymeta::newExpansionContext()
                fn <- body(load_fn)
                dln <- attr(selected_dataset_list(), "dataset_list_name")
                .ec$substituteMetaReactive(selected_dataset_list, function() {
                  # This metaExpression contains part of the logic of selected dataset list, add date_range and
                  # attribute. It is not ideal as they may get desynchronized in the future
                  sm_me({
                    # local(): a return() in load_fn ends the load only, the steps below still run
                    df <- local(..(fn))

                    # (s) Backwards compatibility this should not be here
                    df <- dv.manager::from_char_vars_to_factor_vars_dataset_list(df)
                    df <- dv.manager::from_grouped_tbl_to_df_dataset_list(df)
                    # (e) Backwards compatibility this should not be here

                    df <- dv.manager::add_date_range(df)
                    attr(df, "dataset_list_name") <- ..(dln)
                    df
                  })
                })
                .ec
              })

              get_code_in_context <- function(x) {
                shinymeta::expandChain(
                  x,
                  .expansionContext = ec
                ) |>
                  shinymeta::formatCode(formatter = format_odg_code, width = 400L) |>
                  as.character() |>
                  paste(collapse = "\n")
              }

              # Order of calls to get_code_in_context is relevant, once an element has been expanded in a given
              # expansion context, any additional attempt to expand it will return an empty string
              # Therefore we need to make sure that all relevant elements are included in the report and also
              # in the correct order. It is better to resolve those outside of the call as the internal order of
              # resolving due to promises may not be the same.
              #> x <- function() message("x")
              #> y <- function() message("y")
              #> z <- function(a,b){b;a}
              #> z(x(), y())

              data_code <- get_code_in_context(invisible(unfiltered_dataset_list_with_filter_info()))
              filtered_data_code <- get_code_in_context(invisible(filtered_dataset_list()))

              date_section <- build_date_section(selected_dataset_list, date_range, get_code_in_context)
              in_app_hashes <- hash_dataset_list(selected_dataset_list())
              hardcoded_hash_section <- build_hardcoded_hash_section(in_app_hashes)
              dynamic_hash_section <- build_dynamic_hash_section(
                selected_dataset_list,
                in_app_hashes,
                output_format,
                get_code_in_context
              )

              filter_txt_section <- build_filter_txt_section(filter_odg, output_format, get_code_in_context)

              filter_reference_list_txt_section <- build_filter_reference_section(
                filter_odg,
                output_format,
                get_code_in_context
              )

              log_inform("Preprocessing ODG elements")
              selected_odg_elements <- preprocess_odg_elements(
                odg_elements[names(is_output_selected_for_odg)[is_output_selected_for_odg]],
                output_format,
                get_code_in_context
              )

              log_inform("Creating rmarkdown")
              rmarkdown <- build_odg_rmd(
                selected_odg_elements = selected_odg_elements,
                output_format = output_format,
                data_code = data_code,
                filtered_data_code = filtered_data_code,
                sections = list(
                  date = date_section,
                  hardcoded_hash = hardcoded_hash_section,
                  dynamic_hash = dynamic_hash_section,
                  filter_txt = filter_txt_section,
                  filter_reference = filter_reference_list_txt_section
                ),
                templates = list(
                  header = ODG$TEMPLATES$HEADER[[output_format]],
                  session_info = ODG$TEMPLATES$SESSION_INFO[[output_format]],
                  footer = ODG$TEMPLATES$FOOTER[[output_format]]
                )
              )

              log_inform("Rendering rmarkdown")
              header <- paste(
                readLines(system.file("odg_files/header.tex", package = "dv.manager", mustWork = TRUE), warn = FALSE),
                collapse = "\n"
              )
              rendered_zip_path <- callr::r(
                render_odg_document,
                args = list(
                  rmarkdown = rmarkdown,
                  header = header,
                  pdf_attach_function = pdf_attach,
                  absolute_zip_path = absolute_zip_path,
                  document_name = document_name,
                  quiet = FALSE # We want to access it in the app log
                ),
                show = TRUE
              )
              error_msg_string <- attr(rendered_zip_path, "error_msg")
              if (length(error_msg_string) > 0) {
                log_warn(sprintf(
                  "Error while generating output documentation: %s",
                  error_msg_string
                ))
                # The zip is still downloaded, it carries error.txt
                shiny::showNotification(ODG$MSG$RENDER_FAILED, type = "error", duration = NULL)
              }
              attr(rendered_zip_path, "error_msg") <- NULL
            }),
            error = function(e) {
              # e.g. an invalid `load_fn`, a filter that cannot be applied (silent error, empty message), no zip
              # command or a crashed subprocess
              log_warn(sprintf(
                "Error while generating output documentation (%s): %s",
                class(e)[[1]],
                conditionMessage(e)
              ))
              shiny::showNotification(ODG$MSG$GENERATION_FAILED, type = "error", duration = NULL)
              stop(e)
            }
          )
        }
      )
    })
  }
}

# Convoluted way of having a testable server function
# TestServer reads the caller environment
# Therefore, when running a wrapped function like
# nolint start
# function(opts){
#    function(input,output,session){
#     # This environment is returned not the one inside
#      app_server_(input, output, session, opts)
#   }
# }
# No instropection of the internals of app_server_ is possible
# nolint end

app_server_test <- function(opts) {
  # Remove opts argument. It will be taken from this closure
  f <- rlang::new_function(rlang::exprs(input = , output = , session = ), rlang::fn_body(app_server_))
  f
}
