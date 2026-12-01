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

  # `shiny::testServer()` sessions have no restore context
  bmk <- if (is.null(session$restoreContext)) list() else session$restoreContext$asList()
  bmk_input <- bmk[["input"]]
  bmk_values <- bmk[["values"]]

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

  # Check if dataset must be reloaded in the next session
  check_data_reload(reload_period)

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

  dataset_list <- local({
    ..t$add_period("selected_dataset_list", TRUE)
    on.exit(..t$add_period("selected_dataset_list", FALSE))

    if (length(dataset_lists) > 0) {
      dataset_list_name <- bmk_input[[ns(ID$DATASET_LIST_SELECTOR)]]
      if (!checkmate::test_choice(dataset_list_name, names(dataset_lists))) {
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

    # The ODG document prepares the dataset list it loads with the same function
    prepare_dataset_list(dataset_list, dataset_list_name)
  })

  subgroups <- local({
    # TODO: This bookmark could probably be moved into subgroup module so we don't have to call an "internal".
    # Right now is not granted and my impression is this chunk should be stable in the future

    subgroup_values_id <- ns(shiny::NS(ID$SUBGROUP, ID_SG$BOOKMARKED_SUBGROUPS))

    if (
      (enable_subgroup) &&
        (subgroup_values_id %in% names(bmk_values)) &&
        !is.null(bmk_values[[subgroup_values_id]])
    ) {
      subgroups <- bmk_values[[subgroup_values_id]]
    } else {
      subgroups <- list()
    }
  })

  applied_subgroups <- local({
    ..t$add_period("apply_subgroups", TRUE)
    on.exit(..t$add_period("apply_subgroups", FALSE))

    res <- apply_subgroups(
      dataset_list,
      subject_filter_dataset_name,
      filter_key_var,
      subgroups
    )

    for (error in res[["error_list"]]$get_messages()) {
      shiny::showNotification(error, type = "warning")
    }

    res[["result"]]
  })

  incorrect_subgroups <- applied_subgroups[["incorrect_subgroups"]]

  if (enable_subgroup) {
    # Before `dataset_list` gets the subgroups: new subgroups are defined on the dataset list without them
    subgroup_server <- mod_subgroup_server(
      ID$SUBGROUP,
      dataset_list,
      subgroups,
      incorrect_subgroups,
      subject_filter_dataset_name,
      filter_key_var
    )
  }

  dataset_list <- applied_subgroups[["dataset_list"]]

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

  json_filter <- new_filter_server(
    ID$FILTER,
    dataset_list
  )

  filter_info <- shiny::reactive({
    filter_info <- filter_info_from_json(dataset_list, json_filter(), filter_key_var)

    shiny::req(
      !filter_info[["error_list"]]$any_has_class(FC$ERRORS$FILTER_IS_NA$class) &&
        !filter_info[["error_list"]]$any_has_class(
          FC$ERRORS$UNFILTERED_DATASET_LIST_NAME_FILTER_DATASET_LIST_NAME_MISMATCH$class
        )
    )

    if (filter_info[["error_list"]]$any()) {
      msg <- shiny::div(
        shiny::p(paste(filter_info[["error_list"]]$get_messages(), collapse = "; ")),
        shiny::p("Please select a valid filter or clear current filter to continue")
      )
      shiny::showNotification(msg, type = "error", duration = NULL)
      shiny::req(FALSE)
    }

    list(
      info = filter_info[["result"]][["filter_info"]],
      subjects = filter_info[["result"]][["subjects"]]
    )
  })

  observe_filter_row_count(ID$FILTER, shiny::reactive(filter_info()[["info"]]))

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

  # Backward compatibility only, to be removed
  unfiltered_dataset_list_with_filter_info <- shiny::reactive({
    r_filter_info <- filter_info()
    new_unfiltered_dataset_list_with_filter_info(
      dataset_list,
      r_filter_info[["info"]]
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
    static_dataset_list = dataset_list,
    filter_info = filter_info,
    filter_metadata = list(
      output = shiny::reactive({
        log_warn(
          "You are using afmm[['filter_metadata']][['output']]. This is not a public element and it may disappear or be modified without notice"
        )
        # `list(parsed, raw)`, or `NA_character_` before the filter sends its state
        r_filter_from_json_filter(json_filter(), ns(ID$FILTER))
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

  output[["dataset_date"]] <- shiny::renderText({
    paste0("Dataset date: ", dv.manager::format_date_range(attr(dataset_list, "date_range")))
  })

  #### Options modal

  shiny::observeEvent(input$open_options_modal, {
    shiny::showModal(create_info_modal(session = session, input = input, ns = ns))
  })

  ### ODG
  if (isTRUE(opts[["enable_odg"]])) {
    local({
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
        load_fn <- attr(dataset_list, "load_fn")
        # It goes into the document without its environment, see vignette("odg")
        if (!checkmate::test_function(load_fn, nargs = 0)) {
          dataset_list_name <- attr(dataset_list, "dataset_list_name")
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
              document_name <- sanitize_odg_file_name(input[[ODG$ID$FILE_NAME]])

              # The ODG menu already refuses to open for such a `load_fn`, the download does not rely on it
              load_fn <- attr(dataset_list, "load_fn")
              if (!checkmate::test_function(load_fn, nargs = 0)) {
                stop(sprintf(
                  "`load_fn` of dataset list `%s` must be a function without arguments",
                  attr(dataset_list, "dataset_list_name")
                ))
              }

              # The dataset list and the subgroups are fixed for the session, only the filter is read now.
              # `filter_info()` `req()`s while the filter has errors, a silent error that leaves no file
              data_code <- build_odg_data_code(
                load_fn = load_fn,
                dataset_list_name = attr(dataset_list, "dataset_list_name"),
                subject_filter_dataset_name = subject_filter_dataset_name,
                filter_key_var = filter_key_var,
                subgroups = subgroups,
                incorrect_subgroups = incorrect_subgroups,
                filter_json = shiny::isolate({
                  filter_info()
                  json_filter()
                })
              )

              # The document hashes its dataset list with the subgroups too
              in_app_hashes <- hash_dataset_list(dataset_list)

              log_inform("Preprocessing ODG elements")
              selected_odg_elements <- preprocess_odg_elements(
                odg_elements[names(is_output_selected_for_odg)[is_output_selected_for_odg]]
              )

              log_inform("Creating rmarkdown")
              rmarkdown <- build_odg_rmd(
                selected_odg_elements = selected_odg_elements,
                data_code = data_code,
                sections = list(
                  date = build_date_section(),
                  hardcoded_hash = build_hardcoded_hash_section(in_app_hashes),
                  dynamic_hash = build_dynamic_hash_section(in_app_hashes),
                  filter_txt = build_filter_txt_section(),
                  filter_reference = build_filter_reference_section()
                ),
                templates = list(
                  header = ODG$TEMPLATES$HEADER,
                  session_info = ODG$TEMPLATES$SESSION_INFO,
                  footer = ODG$TEMPLATES$FOOTER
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

#' The `unfiltered_dataset_list_with_filter_info` list of `afmm`, kept for backward compatibility, to be removed
#'
#' The ODG document builds its variable of the same name with it.
#'
#' @param unfiltered_dataset_list `[list]` Dataset list with the subgroups, before the filter.
#' @param filter_info `[list]` `result$filter_info` of `filter_info_from_json()`.
#' @return `[list]` `unfiltered_dataset_list`, `filter_info` and `get_filtered_dataset`.
#' @keywords internal
#' @noRd
new_unfiltered_dataset_list_with_filter_info <- function(
  unfiltered_dataset_list,
  filter_info
) {
  list(
    unfiltered_dataset_list = unfiltered_dataset_list,
    filter_info = filter_info,
    # Old call shape `x[["get_filtered_dataset"]](x, name, vars, mask)`
    get_filtered_dataset = function(ufdsl_list, name, vars, mask) {
      dv.manager::get_filtered_dataset(
        ufdsl_list[["unfiltered_dataset_list"]],
        ufdsl_list[["filter_info"]],
        name,
        vars,
        mask
      )
    }
  )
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
