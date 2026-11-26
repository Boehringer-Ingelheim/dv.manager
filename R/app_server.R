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
    "enable_odg" = get_config("odg")[["enable"]],
    "onBookmarked" = function(...) shiny::onBookmarked(...)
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

  bmk_input <- session$restoreContext$asList()$input
  bmk_values <- session$restoreContext$asList()$values

  ..t$add_period("app_server_", TRUE)
  on.exit(..t$add_period("app_server_", FALSE), add = TRUE)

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

  onBookmarked <- opts[["onBookmarked"]]

  public_odg_ids <- do.call(poc, unclass(ODG$VARNAME)[!endsWith(names(ODG$VARNAME), "_")])
  afmm_static[["odg"]] <- list(
    id = public_odg_ids
  )

  ######################################

  # TODO: Check when several users load the app datasets are loaded only once
  # Current state (commit following 4e1cd920e2ef3c247ff5954615fd70d5fdf2af5e)
  #   - Static dataset lists are not duplicated. R copy on demand prevents this
  #     - Subgroups add only their new columns per session
  #     - Filtered_dataset makes a copy of the filtered rows
  #   - Dataset lists given as functions are generally duplicated once sessions use two or more of them.
  #     - `cache_dataset_list_function()` holds a single list per process: a session on FN2 replaces the cached FN1, the
  #     sessions on FN1 keep their copy, and the next FN1 session loads a second copy. Not sure we want to touch this
  #     currently.
  #   Measured using `lobstr::obj_size()`
  #   Through the server: keep `dataset_list` from several testServer() sessions with `<<-` and compare the same way

  # TODO: Run checkers more efficiently

  selected_dataset_list <- local({
    ..t$add_period("selected_dataset_list", TRUE)
    on.exit(..t$add_period("selected_dataset_list", FALSE))

    if (length(dataset_lists) > 0) {
      if (ns(ID$DATASET_LIST_SELECTOR) %in% names(bmk_input)) {
        dataset_list_name <- bmk_input[[ns(ID$DATASET_LIST_SELECTOR)]]
      } else {
        dataset_list_name <- names(dataset_lists)[[1]]
      }
      dataset_list <- dataset_lists[[dataset_list_name]]
    } else {
      dataset_list_name <- NULL
      dataset_list <- list()
    }

    if (is.function(dataset_list)) {
      dataset_list <- dataset_list()
    }

    dataset_list <- dv.manager::add_date_range(dataset_list)
    attr(dataset_list, "dataset_list_name") <- dataset_list_name
    dataset_list
  })

  subgroups <- if (enable_subgroup) bmk_values[[ns(shiny::NS(ID$SUBGROUP, ID_SG$BOOKMARKED_SUBGROUPS))]]
  subgroups <- subgroups %||% list()

  dataset_list <- selected_dataset_list
  incorrect_subgroups <- character(0)
  if (length(subgroups) > 0) {
    ..t$add_period("apply_subgroups", TRUE)
    res_apply_subgroups <- dv.manager::apply_subgroups(
      selected_dataset_list,
      subject_filter_dataset_name,
      filter_key_var,
      subgroups
    )
    ..t$add_period("apply_subgroups", FALSE)

    for (error in res_apply_subgroups[["error_list"]]$get_messages()) {
      shiny::showNotification(error, type = "warning")
    }
    dataset_list <- res_apply_subgroups[["result"]][["dataset_list"]]
    incorrect_subgroups <- res_apply_subgroups[["result"]][["incorrect_subgroups"]]
  }

  if (enable_subgroup) {
    subgroup_server <- mod_subgroup_server(
      ID$SUBGROUP,
      selected_dataset_list,
      subgroups,
      incorrect_subgroups,
      subject_filter_dataset_name,
      filter_key_var
    )
  }

  # Bookmarks the app and shows `modal(url)` to open the bookmark here or in a new tab
  offer_bookmark <- function(modal) {
    # onBookmarked() errors in modules, it lives in the root session.
    # Registered and unregistered so when using the regular bookmark button the behavior is the same
    unregister <- onBookmarked(function(url) shiny::showModal(modal(url)))
    on.exit(unregister())
    session[["doBookmark"]]()
  }

  if (!is.null(startup_msg)) {
    shiny::showModal(startup_msg)
  }

  log_inform(sprintf("Filtering key: %s", filter_key_var))

  filter_info <- new_filter_server(
    ID$FILTER,
    dataset_list,
    subject_filter_dataset_name,
    filter_key_var
  )

  filtered_dataset_list <- shiny::reactive(
    {
      ..t$add_period("filtered_dataset_list", TRUE)
      on.exit(..t$add_period("filtered_dataset_list", FALSE))
      r_filter_info <- filter_info()[["info"]]
      fd <- dv.manager::get_filtered_dataset_list(dataset_list, r_filter_info)
      ..t$add_event("received filtered_dataset_list")
      fd
    }
  )

  # Backward compatibility only, to be removed. Keeps the fields it had before the dataset list became static
  unfiltered_dataset_list_with_filter_info <- shiny::reactive({
    r_filter_info <- filter_info()
    list(
      unfiltered_dataset_list = dataset_list,
      filter_info = r_filter_info[["info"]],
      # Old call shape `x[["get_filtered_dataset"]](x, name, vars, mask)`
      get_filtered_dataset = function(unfiltered_dataset_list_with_filter_info, name, vars, mask) {
        dv.manager::get_filtered_dataset(
          unfiltered_dataset_list_with_filter_info[["unfiltered_dataset_list"]],
          unfiltered_dataset_list_with_filter_info[["filter_info"]],
          name,
          vars,
          mask
        )
      },
      error_list = r_filter_info[["error_list"]],
      dataset_list_filter = dv.manager::r_filter_from_json_filter(r_filter_info[["json"]], "main_server")
    )
  })

  shiny::observeEvent(
    {
      input[[ID$NAV_HEADER]]
      filter_info() # FIXME: We depend on this because redrawing the filter replaces the elements on the screen and removes the hidden property
      # We don't want to redraw everytime we switch tabs an alternative to this strategy should be found (hovng)
    },
    {
      all_nm <- names(dataset_list)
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
      dataset_list
    }),
    filtered_dataset = shiny::reactive({
      log_warn(
        "(Message for the module developer) afmm[[\"filtered_dataset\"]] will be deprecated in future versions. Please replace by afmm[[\"filtered_dataset_list\"]]."
      ) # nolintr
      filtered_dataset_list()
    }),
    unfiltered_dataset_list = shiny::reactive({
      dataset_list
    }),
    filtered_dataset_list = filtered_dataset_list,
    unfiltered_dataset_list_with_filter_info = unfiltered_dataset_list_with_filter_info,
    filter_info = filter_info,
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
        attr(dataset_list, "dataset_list_name")
      }),
      date_range = shiny::reactive({
        "(Message for the module developer) afmm[[\"dataset_metadata\"]][[\"date_range\"]] will be deprecated in future versions. Please replace by attr(afmm[[\"unfiltered_dataset_list_with_filter_info\"]]()[[\"unfiltered_dataset_list\"]], \"date_range\")."
        attr(dataset_list, "date_range")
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
    # Dataset list is fixed for the session
    # Selecting another one bookmarks the app with the new selection
    # And opens it here or in a new tab
    shiny::observeEvent(
      input[[ID$DATASET_LIST_SELECTOR]],
      {
        loaded_dataset_list_name <- attr(dataset_list, "dataset_list_name")
        requested_dataset_list_name <- input[[ID$DATASET_LIST_SELECTOR]]
        shiny::req(!identical(requested_dataset_list_name, loaded_dataset_list_name))

        offer_bookmark(function(url) {
          dataset_list_bookmark_modal(requested_dataset_list_name, loaded_dataset_list_name, url)
        })

        # Bookmark holds the selection so we return it back to the previous dataset
        shiny::updateSelectInput(session, ID$DATASET_LIST_SELECTOR, selected = loaded_dataset_list_name)
      },
      ignoreInit = TRUE
    )
    # Once everything data is ready we wait until all modules have been processed. Onflushed runs once all observers and
    # outputs are finished.
    # This also fires on every filter change, update (not show) so the overlay only appears while loading a dataset list
    shiny::observeEvent(filter_info(), {
      session[["sendCustomMessage"]]("dv_manager_update_overlay_if_visible", list(message = "Setting up modules"))
      session[["onFlushed"]](function() session[["sendCustomMessage"]]("dv_manager_hide_overlay", list()), once = TRUE)
    })
  } else {
    session[["sendCustomMessage"]]("dv_manager_hide_overlay", list())
  }

  if (enable_subgroup) {
    # Subgroups are fixed for the session
    # Applying the edited subgroups bookmarks the app with them
    # And opens it here or in a new tab
    shiny::observeEvent(
      subgroup_server[["subgroups"]](),
      {
        status <- get_subgroup_status(subgroup_server[["subgroups"]](), subgroups)
        shiny::req(any(status != STATUS_SG$APPLIED))

        offer_bookmark(function(url) subgroup_bookmark_modal(status, url))

        # Bookmark holds the requested subgroups so we return them back to the ones applied in this tab
        subgroup_server[["subgroups"]](subgroups)
      },
      ignoreInit = TRUE
    )
  }

  # Dataset name and date

  output$dataset_name <- shiny::renderText({
    paste0("Dataset name: ", attr(dataset_list, "dataset_list_name"))
  })

  date_range <- local({
    dr <- attr(dataset_list, "date_range")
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
  })

  output[["dataset_date"]] <- shiny::renderText({
    paste0("Dataset date: ", date_range)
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

#' Modal offering a dataset list bookmark
#'
#' @param requested_dataset_list_name `[character(1)]` dataset list restored by `url`
#' @param loaded_dataset_list_name `[character(1)]` dataset list kept by the current tab
#' @param url `[character(1)]` bookmark URL
#' @return `[shiny.tag]` modal dialog
#' @keywords internal
dataset_list_bookmark_modal <- function(requested_dataset_list_name, loaded_dataset_list_name, url) {
  pill <- function(x, class) shiny::tags[["span"]](class = paste("badge rounded-pill", class), x)

  bookmark_modal(
    title = "Switch dataset list?",
    shiny::div(
      class = "d-flex flex-wrap align-items-center gap-1",
      shiny::tags[["span"]](class = "me-1", "Dataset list:"),
      pill(loaded_dataset_list_name, "text-bg-light border"),
      shiny::icon("arrow-right"),
      shiny::tags[["span"]](class = "visually-hidden", "to"),
      pill(requested_dataset_list_name, "text-bg-primary")
    ),
    url = url,
    action = "Switch"
  )
}

#' Modal offering a subgroup bookmark
#'
#' @param status `[character(n)]` subgroup status of `url` against the current tab, from `get_subgroup_status()`
#' @param url `[character(1)]` bookmark URL
#' @return `[shiny.tag]` modal dialog
#' @keywords internal
subgroup_bookmark_modal <- function(status, url) {
  changes <- status[status != STATUS_SG$APPLIED]
  changes <- changes[order(match(changes, c(STATUS_SG$ADDED, STATUS_SG$CHANGED, STATUS_SG$REMOVED)))]

  bookmark_modal(
    title = "Apply subgroup changes?",
    shiny::div(
      class = "d-flex flex-wrap align-items-center gap-1",
      shiny::tags[["span"]](class = "me-1", "Changes:"),
      lapply(names(changes), function(nm) subgroup_pill(nm, changes[[nm]]))
    ),
    url = url,
    action = "Apply changes"
  )
}

#' Modal offering to open a bookmark here or in a new tab
#'
#' @param title `[character(1)]` modal title, a question naming the action
#' @param ... `[shiny.tag]` modal body
#' @param url `[character(1)]` bookmark URL
#' @param action `[character(1)]` label of the button that opens `url` here, the verb of `title`
#' @return `[shiny.tag]` modal dialog
#' @details A split button: the label opens `url` in this tab, the icon on its right in a new tab. The bookmark opens
#' from the click handlers, a `window.open()` from a server message is not a user gesture and popup blockers stop it.
#' `<button>`s and not `<a>`s because Bootstrap 5 cancels the navigation of an `<a data-bs-dismiss>`.
#' @keywords internal
bookmark_modal <- function(title, ..., url, action) {
  open_button <- function(onclick, title, ...) {
    shiny::tags[["button"]](
      type = "button",
      `data-bs-dismiss` = "modal",
      `data-url` = url,
      onclick = onclick,
      title = title,
      ...
    )
  }

  new_tab_title <- sprintf("%s in a new tab, this tab stays as it is", action)

  shiny::modalDialog(
    title = title,
    ...,
    footer = shiny::tagList(
      shiny::modalButton("Cancel"),
      shiny::div(
        class = "btn-group",
        role = "group",
        `aria-label` = action,
        open_button(
          "window.location.assign(this.dataset.url);",
          sprintf("%s here, this tab reloads", action),
          class = "btn btn-primary",
          action
        ),
        open_button(
          "window.open(this.dataset.url, '_blank');",
          new_tab_title,
          class = "btn btn-primary px-2",
          # Divides the two parts, both are the same color
          style = "border-left-color: rgba(255, 255, 255, 0.5);",
          `aria-label` = new_tab_title,
          shiny::icon("arrow-up-right-from-square")
        )
      )
    ),
    easyClose = TRUE
  )
}
