MAX_CATEGORIES <- 10

ID_SG <- poc(
  SUBGROUP_NAME = "subgroup_name",
  SUBGROUP_LABEL = "subgroup_label",
  SUBGROUP_CAT_NUM = "subgroup_cat_num",
  SUBGROUP_CAT_CONTAINER = "subgroup_cat_container",
  ADD_SUBGROUP = "add_subgroup",
  SUBGROUPS = "subgroups",
  FILTER = "filter",
  ASSIGN_BTN = "assign_button",
  CLEAR_ASSIGN_BTN = "clear_assign_button",
  LABEL_PREFIX = "label_",
  LABEL_OTHERS = "label_others",
  ACCORDION = "accordion",
  CHECK_SUBGROUP = "check_subgroup",
  REMOVE_SUBGROUP = "remove_subgroup",
  RESTORE_SUBGROUP = "restore_subgroup",
  APPLY_SUBGROUPS = "apply_subgroups",
  DISCARD_SUBGROUP_CHANGES = "discard_subgroup_changes",
  # Bookmark value, the same name as before subgroups were fixed for the session so older bookmarks restore them
  BOOKMARKED_SUBGROUPS = "subgroups"
)

MSG_SG <- poc(
  SHOW_HIDE_DATASET_FILTERS = "show_hide_dataset_filters"
)

STATUS_SG <- poc(
  APPLIED = "applied",
  ADDED = "added",
  CHANGED = "changed",
  REMOVED = "removed"
)

#' Status of each subgroup in the module vs those already applied
#'
#' @param draft `[list]` being edited, named by subgroup, contains the filter
#' @param applied `[list]`  applied in the tab, named by subgroup, contains the filter
#' @return `[character(n)]` one of STATUS_SG per subgroup, named by subgroup, sorted as in draft
#' @keywords internal
get_subgroup_status <- function(draft, applied) {
  subgroup_names <- union(names(draft), names(applied))
  status <- vapply(
    subgroup_names,
    function(nm) {
      if (!nm %in% names(applied)) {
        STATUS_SG$ADDED
      } else if (!nm %in% names(draft)) {
        STATUS_SG$REMOVED
      } else if (identical(draft[[nm]], applied[[nm]])) {
        STATUS_SG$APPLIED
      } else {
        STATUS_SG$CHANGED
      }
    },
    character(1)
  )
  stats::setNames(status, subgroup_names)
}

#' Pill with a subgroup name and its change
#'
#' @param subgroup_name `[character(1)]` subgroup name
#' @param subgroup_status `[character(1)]` one of `STATUS_SG`
#' @param ... `[shiny.tag]` content after the name, e.g. a button
#' @param incorrect `[logical(1)]` an applied subgroup that could not be applied to the data
#' @return `[shiny.tag]` span
#' @details Changes are told apart by an icon and a hidden text, not only by color.
#' @keywords internal
subgroup_pill <- function(subgroup_name, subgroup_status, ..., incorrect = FALSE) {
  icon <- NULL
  if (subgroup_status == STATUS_SG$ADDED) {
    class <- "bg-success-subtle text-success-emphasis border border-success-subtle"
    icon <- "plus"
    title <- "To be added"
  } else if (subgroup_status == STATUS_SG$CHANGED) {
    class <- "bg-warning-subtle text-warning-emphasis border border-warning-subtle"
    icon <- "pen"
    title <- "To be changed"
  } else if (subgroup_status == STATUS_SG$REMOVED) {
    class <- "bg-danger-subtle text-danger-emphasis border border-danger-subtle text-decoration-line-through"
    icon <- "minus"
    title <- "To be removed"
  } else if (incorrect) {
    class <- "bg-danger text-white"
    title <- "Could not be applied to this data"
  } else {
    class <- "text-bg-secondary"
    title <- NULL
  }

  shiny::tags[["span"]](
    class = paste("badge rounded-pill w-auto", class),
    title = title,
    if (!is.null(icon)) shiny::icon(icon, class = "me-1"),
    if (!is.null(title)) shiny::tags[["span"]](class = "visually-hidden", paste0(title, ": ")),
    subgroup_name,
    ...
  )
}

build_subgroup_category_ui <- function(
  cat_num,
  cat_assignments,
  selected_dataset_list,
  filter_key_var,
  ns,
  get_cat_label_id,
  label_others_id,
  assign_btn_id,
  clear_assign_btn_id,
  current_values
) {
  ui <- vector(mode = "list", length = cat_num)
  is_multicat <- cat_num > 2

  # For multi-category subgroups, compute conflicts between categories
  category_conflicts <- NULL
  if (is_multicat) {
    non_other_cat_num <- cat_num - 1
    cat_subjects <- vector(mode = "list", length = non_other_cat_num)
    category_conflicts <- vector(mode = "list", length = non_other_cat_num)
    category_conflicts[] <- list(integer(0))

    for (idx in seq_len(cat_num - 1)) {
      assigned_filter <- cat_assignments[[idx]]
      if (checkmate::test_string(assigned_filter, min.chars = 1)) {
        parsed_assigned_filter <- deserialize_filter_state_from_client(assigned_filter)[["filters"]][["subject_filter"]]
        cat_subjects[[idx]] <- create_subject_filter_info(
          selected_dataset_list,
          parsed_assigned_filter,
          filter_key_var
        )[["subjects"]]

        for (jdx in seq_len(idx - 1)) {
          if (length(intersect(cat_subjects[[idx]], cat_subjects[[jdx]])) > 0) {
            category_conflicts[[idx]] <- union(category_conflicts[[idx]], jdx)
            category_conflicts[[jdx]] <- union(category_conflicts[[jdx]], idx)
          }
        }
      } else {
        category_conflicts[[idx]] <- NA_integer_
      }
    }
  }

  # Build UI for each regular category (not "others")
  for (idx in seq_len(cat_num - 1)) {
    label_id <- get_cat_label_id(idx)

    if (is_multicat) {
      conflicts <- category_conflicts[[idx]]

      if (identical(conflicts, NA_integer_)) {
        status_icon <- shiny::icon("circle-question", class = "text-warning", title = "Pending assignment")
        clear_disabled <- TRUE
      } else if (length(conflicts) == 0) {
        status_icon <- shiny::icon("circle-check", class = "text-success", title = "Correct")
        clear_disabled <- FALSE
      } else {
        icon_title <- paste(
          "Category",
          idx,
          "shares at least one subject with categories",
          paste(conflicts, collapse = ",")
        )
        status_icon <- shiny::icon("circle-xmark", class = "text-danger", title = icon_title)
        clear_disabled <- FALSE
      }

      ui[[idx]] <- shiny::div(
        shiny::div(
          style = "display: flex; align-items:baseline; gap: 2px",
          shiny::textInput(
            ns(label_id),
            label = NULL,
            placeholder = paste("Label for category", idx),
            value = current_values[idx]
          ),
          shiny::tags[["button"]](
            shiny::icon("user-plus"),
            class = "btn btn-sm mb-3 btn-default",
            title = "Assign filtered subjects",
            onclick = sprintf(
              "Shiny.setInputValue('%s', '%d', { priority: 'event' })",
              ns(assign_btn_id),
              idx
            )
          ),
          shiny::tags[["button"]](
            shiny::icon("user-minus"),
            class = "btn btn-sm mb-3 btn-default",
            title = "Clear assignment",
            onclick = sprintf(
              "Shiny.setInputValue('%s', '%d', { priority: 'event' })",
              ns(clear_assign_btn_id),
              idx
            ),
            disabled = if (clear_disabled) NA_character_ else NULL
          ),
          status_icon
        )
      )
    } else {
      ui[[idx]] <- shiny::div(
        shiny::div(
          style = "display: flex",
          shiny::textInput(
            ns(label_id),
            label = NULL,
            placeholder = paste("Label for category", idx),
            value = current_values[idx]
          )
        )
      )
    }
  }

  # Build "others" category UI (always right-aligned, no buttons)
  ui[[cat_num]] <- shiny::div(
    style = "display: flex; justify-content: flex-end;",
    shiny::textInput(
      ns(label_others_id),
      label = NULL,
      placeholder = "Label for other subjects",
      value = current_values[cat_num]
    )
  )

  ui
}

mod_subgroup_ui <- function(id, subject_filter_dataset_name, show_UI) {
  ns <- shiny::NS(id)
  if (!show_UI) {
    shiny::div(
      class = "p-1",
      shiny::p("No datasets")
    )
  } else {
    list(
      shiny::div(
        class = "p-1",
        shiny::textInput(ns(ID_SG$SUBGROUP_NAME), label = NULL, placeholder = "Enter subgroup name"),
        shiny::textInput(ns(ID_SG$SUBGROUP_LABEL), label = NULL, placeholder = "Enter subgroup label"),
        shiny::div(
          style = "display: flex; align-items:baseline",
          shiny::span("Categories in subgroup", class = "mb-3 pe-1"),
          shiny::selectInput(
            ns(ID_SG$SUBGROUP_CAT_NUM),
            NULL,
            choices = 2:MAX_CATEGORIES,
            selected = 2,
            width = "auto",
            selectize = FALSE
          )
        ),
        shiny::uiOutput(ns(ID_SG$SUBGROUP_CAT_CONTAINER)),
        shiny::actionButton(ns(ID_SG$ADD_SUBGROUP), label = "Add subgroup", class = "btn-sm", style = "flex: 2;"),
        shiny::uiOutput(ns(ID_SG$SUBGROUPS))
      ),
      new_filter_ui(ns(ID_SG$FILTER), subject_filter_dataset_name)
    )
  }
}

validate_subgroup_name <- function(subgroup_name, subject_dataset, subject_filter_dataset_name) {
  errors <- new_error_list()

  if (!checkmate::test_string(subgroup_name, min.chars = 1, pattern = "^[A-Za-z0-9_.]+$")) {
    errors$push("Subgroup name is empty or has non alphanumeric characters (`_` and `.` are allowed)")
  }

  if (subgroup_name %in% names(subject_dataset)) {
    errors$push(sprintf(
      "Subgroup name: `%s` is already a column name in the dataset `%s`",
      subgroup_name,
      subject_filter_dataset_name
    ))
  }

  return(errors)
}

#' @describeIn odg_exported_functions Apply configured subgroups to the subject-level dataset. Returns
#'   `list(result = safe_list(dataset_list, correct_subgroups, incorrect_subgroups), error_list)`.
#' @param subject_filter_dataset_name Name of the subject-level dataset in `dataset_list` subgroups are added to.
#' @param subgroups Named list of subgroup definitions (`label`, `cat_labels`, `cat_filters`).
#' @export
apply_subgroups <- (function(dataset_list, subject_filter_dataset_name, filter_key_var, subgroups) {
  error_list <- new_error_list()

  if (length(subgroups) == 0) {
    res <-
      list(
        result = safe_list(
          dataset_list = dataset_list,
          correct_subgroups = character(0),
          incorrect_subgroups = character(0)
        ),
        error_list = error_list
      )
  } else {
    subject_dataset <- dataset_list[[subject_filter_dataset_name]]
    correct_subgroups <- names(subgroups)
    dataset_list_name <- attr(dataset_list, "dataset_list_name")

    for (subgroup_idx in seq_along(subgroups)) {
      name <- names(subgroups)[[subgroup_idx]]
      label <- subgroups[[subgroup_idx]][["label"]]
      cat_labels <- subgroups[[subgroup_idx]][["cat_labels"]]
      cat_filters <- subgroups[[subgroup_idx]][["cat_filters"]]
      log_inform(sprintf("Adding subgroup: %s", name))

      categorized_subject_mask <- rep_len(FALSE, nrow(subject_dataset))
      # `error_list` collects the errors of all subgroups, this flag only those of the current one
      found_error <- FALSE

      if (name %in% names(subject_dataset)) {
        error_list$push(sprintf(
          "Skipping subgroup: `%s`. It is already a column name in the dataset `%s`.",
          name,
          subject_filter_dataset_name
        ))
        found_error <- TRUE
      } else if (any(duplicated(cat_labels))) {
        error_list$push(sprintf("Skipping subgroup: `%s`. Category labels are duplicated.", name))
        found_error <- TRUE
      } else {
        new_var <- rep_len(NA_character_, nrow(subject_dataset))

        for (cat_idx in seq_along(cat_filters)) {
          # Others will be treated separately
          category_label <- cat_labels[[cat_idx]]
          category_filter <- cat_filters[[cat_idx]]
          log_inform(sprintf("Adding category: %s", category_label))

          parsed_category_filter <- deserialize_filter_state_from_client(category_filter)[["filters"]][[
            "subject_filter"
          ]]

          # This should cover the case when it is not possible to apply the filter because the variable it is not
          # available, this may happen when we switch datasets and a variable dissappears unlikely but possible, or
          # between data updates
          category_subjects <- tryCatch(
            create_subject_filter_info(dataset_list, parsed_category_filter, filter_key_var)[["subjects"]],
            error = function(e) e
          )
          if (inherits(category_subjects, "error")) {
            error_list$push(sprintf(
              "Skipping subgroup: `%s`. Generic filtering error: `%s`.",
              name,
              conditionMessage(category_subjects)
            ))
            found_error <- TRUE
            break
          }

          category_mask <- subject_dataset[[filter_key_var]] %in% category_subjects

          if (any(categorized_subject_mask & category_mask)) {
            error_list$push(sprintf("Subgroup: `%s` has at least one subject in two categories", name))
            found_error <- TRUE
            break
          }

          new_var[category_mask] <- category_label
          categorized_subject_mask <- categorized_subject_mask | category_mask
        }

        if (!found_error) {
          other_category_label <- cat_labels[[length(cat_labels)]]
          other_category_mask <- !categorized_subject_mask
          new_var[other_category_mask] <- other_category_label
          subject_dataset[[name]] <- factor(new_var, levels = cat_labels)
          attr(subject_dataset[[name]], "label") <- label
        }
      }

      if (found_error) {
        correct_subgroups <- setdiff(correct_subgroups, name)
      }
    }

    dataset_list[[subject_filter_dataset_name]] <- subject_dataset
    incorrect_subgroups <- setdiff(names(subgroups), correct_subgroups)
    attr(dataset_list, "dataset_list_name") <- dataset_list_name

    res <- list(
      result = safe_list(
        dataset_list = dataset_list,
        correct_subgroups = correct_subgroups,
        incorrect_subgroups = incorrect_subgroups
      ),
      error_list = error_list
    )
  }

  return(res)
}) |>
  shiny::maskReactiveContext()

#' Subgroup Module Server
#'
#' Lets the user define subject subgroups from filter criteria. Subgroups are fixed for the session, `app_server_()`
#' applies the bookmarked ones before the module starts. The user adds and removes subgroups in a draft and applies all
#' the changes at once, which `app_server_()` offers to open here or in a new tab.
#'
#' @param id `[character(1)]` module namespace ID
#' @param dataset_list `[list]` dataset list without subgroups, new subgroups are defined on it
#' @param subgroups `[list]` subgroup definitions applied in this session, see `apply_subgroups()`
#' @param incorrect_subgroups `[character(n)]` names in `subgroups` that could not be applied
#' @param subject_filter_dataset_name `[character(1)]` dataset in `dataset_list` subgroups are added to
#' @param filter_key_var `[character(1)]` subject ID variable
#' @return `[list]` `subgroups`, a `shiny::reactiveVal()` holding the subgroups a bookmark stores. Applying the draft
#'   sets it to the draft, `app_server_()` bookmarks it and sets it back to `subgroups`. `draft_subgroups`, a
#'   `shiny::reactive()` with the subgroups being edited, applied or not
#' @details
#' Binary subgroups have one category defined by a filter and the remaining subjects in the other. Multi-category
#' subgroups (3-10 categories) have one filter per category, which may not share subjects, and an "others" category.
#' @keywords internal
mod_subgroup_server <- function(
  id,
  dataset_list,
  subgroups,
  incorrect_subgroups,
  subject_filter_dataset_name,
  filter_key_var
) {
  mod <- function(input, output, session) {
    ns <- session[["ns"]]

    get_cat_label_id <- function(idx) paste0(ID_SG$LABEL_PREFIX, idx)

    # The subgroups being edited, applied together
    draft_subgroups <- shiny::reactiveVal(subgroups)
    requested_subgroups <- shiny::reactiveVal(subgroups)
    DEFAULT_CAT_ASSIGNMENTS <- vector(mode = "list", length = MAX_CATEGORIES + 1)
    cat_assignments <- shiny::reactiveVal(DEFAULT_CAT_ASSIGNMENTS)

    shiny::setBookmarkExclude({
      c(
        ID_SG$ADD_SUBGROUP,
        ID_SG$SUBGROUP_NAME,
        ID_SG$SUBGROUP_LABEL,
        ID_SG$ACCORDION,
        ID_SG$SUBGROUP_CAT_NUM,
        ID_SG$CHECK_SUBGROUP,
        ID_SG$LABEL_OTHERS,
        ID_SG$ASSIGN_BTN,
        ID_SG$CLEAR_ASSIGN_BTN,
        ID_SG$REMOVE_SUBGROUP,
        ID_SG$RESTORE_SUBGROUP,
        ID_SG$APPLY_SUBGROUPS,
        ID_SG$DISCARD_SUBGROUP_CHANGES,
        get_cat_label_id(1:MAX_CATEGORIES)
      )
    })

    json_filter <- new_filter_server(
      ID_SG$FILTER,
      dataset_list,
      filter_key_var,
      skip_dataset_filters = TRUE
    )

    observe_filter_row_count(
      ID_SG$FILTER,
      shiny::reactive({
        filter_info <- filter_info_from_json(dataset_list, json_filter(), filter_key_var)
        shiny::req(!filter_info[["error_list"]]$any())
        filter_info[["result"]][["filter_info"]]
      })
    )

    # No onRestore(), `app_server_()` reads the bookmarked subgroups before the module starts
    shiny::onBookmark(function(state) {
      state$values[[ID_SG$BOOKMARKED_SUBGROUPS]] <- requested_subgroups()
    })

    output[[ID_SG$SUBGROUP_CAT_CONTAINER]] <- shiny::renderUI({
      r_subgroup_cat_num <- as.integer(input[[ID_SG$SUBGROUP_CAT_NUM]])
      shiny::req(checkmate::test_integer(
        r_subgroup_cat_num,
        lower = 2,
        len = 1,
        upper = MAX_CATEGORIES,
        any.missing = FALSE
      ))

      current_values <- character(r_subgroup_cat_num)
      for (i in seq_len(r_subgroup_cat_num - 1)) {
        current_values[i] <- shiny::isolate(input[[get_cat_label_id(i)]]) %||% ""
      }
      current_values[r_subgroup_cat_num] <- shiny::isolate(input[[ID_SG$LABEL_OTHERS]]) %||% ""

      build_subgroup_category_ui(
        cat_num = r_subgroup_cat_num,
        cat_assignments = cat_assignments(),
        selected_dataset_list = dataset_list,
        filter_key_var = filter_key_var,
        ns = ns,
        get_cat_label_id = get_cat_label_id,
        label_others_id = ID_SG$LABEL_OTHERS,
        assign_btn_id = ID_SG$ASSIGN_BTN,
        clear_assign_btn_id = ID_SG$CLEAR_ASSIGN_BTN,
        current_values = current_values
      )
    })

    # Sends `value` as the input `input_id`, `value` is a JS expression
    set_input_onclick_as_event <- function(input_id, value) {
      sprintf("Shiny.setInputValue('%s', %s, { priority: 'event' })", ns(input_id), value)
    }

    # The draft against the subgroups applied in this tab
    output[[ID_SG$SUBGROUPS]] <- shiny::renderUI({
      status <- get_subgroup_status(draft_subgroups(), subgroups)
      tags <- shiny::tags

      badge_button <- function(input_id, subgroup_name, title, icon_name) {
        tags[["button"]](
          type = "button",
          class = "btn btn-link p-0 ms-1 text-reset",
          style = "font-size: inherit; line-height: 1; vertical-align: baseline;",
          title = title,
          `data-subgroup` = subgroup_name,
          onclick = set_input_onclick_as_event(input_id, "this.dataset.subgroup"),
          shiny::icon(icon_name)
        )
      }

      badge_ui <- vector(mode = "list", length = length(status))

      for (idx in seq_along(status)) {
        subgroup_name <- names(status)[[idx]]
        subgroup_status <- status[[idx]]

        if (subgroup_status == STATUS_SG$REMOVED) {
          button <- badge_button(ID_SG$RESTORE_SUBGROUP, subgroup_name, "Keep subgroup", "rotate-left")
        } else {
          button <- badge_button(ID_SG$REMOVE_SUBGROUP, subgroup_name, "Remove subgroup", "xmark")
        }
        badge_ui[[idx]] <- subgroup_pill(
          subgroup_name,
          subgroup_status,
          button,
          incorrect = subgroup_name %in% incorrect_subgroups
        )
      }

      if (any(status != STATUS_SG$APPLIED)) {
        actions_ui <- tags[["div"]](
          class = "mt-2",
          tags[["div"]](
            style = "display:flex; gap: .25rem",
            tags[["button"]](
              type = "button",
              class = "btn btn-sm btn-primary",
              onclick = set_input_onclick_as_event(ID_SG$APPLY_SUBGROUPS, "true"),
              "Apply changes"
            ),
            tags[["button"]](
              type = "button",
              class = "btn btn-sm btn-default",
              onclick = set_input_onclick_as_event(ID_SG$DISCARD_SUBGROUP_CHANGES, "true"),
              "Discard changes"
            )
          ),
          tags[["small"]](class = "text-muted", "Applying reloads the app with these subgroups, here or in a new tab")
        )
      } else {
        actions_ui <- NULL
      }

      shiny::tagList(
        tags[["div"]](
          class = "mt-2",
          style = "display:flex; flex-wrap: wrap; gap: .25rem",
          badge_ui
        ),
        actions_ui
      )
    })

    shiny::observeEvent(input[[ID_SG$REMOVE_SUBGROUP]], {
      subgroup_name <- input[[ID_SG$REMOVE_SUBGROUP]]
      shiny::req(checkmate::test_string(subgroup_name))
      r_draft_subgroups <- draft_subgroups()
      r_draft_subgroups[[subgroup_name]] <- NULL
      draft_subgroups(r_draft_subgroups)
    })

    shiny::observeEvent(input[[ID_SG$RESTORE_SUBGROUP]], {
      subgroup_name <- input[[ID_SG$RESTORE_SUBGROUP]]
      shiny::req(checkmate::test_string(subgroup_name) && subgroup_name %in% names(subgroups))
      r_draft_subgroups <- draft_subgroups()
      r_draft_subgroups[[subgroup_name]] <- subgroups[[subgroup_name]]
      draft_subgroups(r_draft_subgroups)
    })

    shiny::observeEvent(input[[ID_SG$DISCARD_SUBGROUP_CHANGES]], {
      draft_subgroups(subgroups)
    })

    # `app_server_()` bookmarks the request and offers to open it here or in a new tab
    shiny::observeEvent(input[[ID_SG$APPLY_SUBGROUPS]], {
      requested_subgroups(draft_subgroups())
    })

    shiny::observe({
      json_filter() # FIXME: We depend on this because redrawing the filter replaces the elements on the screen and removes the hidden property
      # We don't want to redraw everytime we switch tabs an alternative to this strategy should be found (hovng)
      # The message sets the a property in the filter with hidden filters, hides and shows directly in the handler by applying the list. When
      # redrawing the property is consulted and the class is applied on draw.

      session$sendCustomMessage(
        MSG_SG$SHOW_HIDE_DATASET_FILTERS,
        list(
          id = ns(ID_SG$FILTER),
          hidden = setdiff(names(dataset_list), subject_filter_dataset_name)
        )
      )
    })

    notify_and_early_out <- function(expr, msg) {
      if (!expr) {
        log_warn(msg)
        shiny::showNotification(msg, type = "error", duration = Inf)
        shiny::req(FALSE)
      }
      NULL
    }

    notify_conditions_and_early_out <- function(x) {
      for (idx in seq_along(x)) {
        log_warn(x[[idx]]$message)
        shiny::showNotification(x[[idx]]$message, type = "error", duration = Inf)
      }

      if (length(x) > 0) {
        shiny::req(FALSE)
      }

      NULL
    }

    shiny::observeEvent(input[[ID_SG$ASSIGN_BTN]], {
      idx <- as.integer(input[[ID_SG$ASSIGN_BTN]])
      new_assignment <- json_filter()
      filter_errors <- filter_info_from_json(dataset_list, new_assignment, filter_key_var)[["error_list"]]
      notify_and_early_out(!filter_errors$any_has_class(FC$ERRORS$FILTER_IS_NA$class), "Filter is not ready")
      # A state that does not apply, e.g. restored from another dataset list, is refused with its own errors
      notify_conditions_and_early_out(filter_errors$get_errors())
      current_assignments <- cat_assignments()
      current_assignments[[idx]] <- new_assignment
      cat_assignments(current_assignments)
    })

    shiny::observeEvent(input[[ID_SG$CLEAR_ASSIGN_BTN]], {
      idx <- as.integer(input[[ID_SG$CLEAR_ASSIGN_BTN]])
      current_assignments <- cat_assignments()
      current_assignments[[idx]] <- NULL
      cat_assignments(current_assignments)
    })

    shiny::observeEvent(input[[ID_SG$ADD_SUBGROUP]], {
      r_subgroup_cat_num <- as.integer(input[[ID_SG$SUBGROUP_CAT_NUM]])
      r_subgroup_name <- input[[ID_SG$SUBGROUP_NAME]]
      r_subgroup_label <- if (checkmate::test_string(input[[ID_SG$SUBGROUP_LABEL]], min.chars = 1)) {
        input[[ID_SG$SUBGROUP_LABEL]]
      } else {
        NULL
      }
      subject_dataset <- dataset_list[[subject_filter_dataset_name]]
      current_subgroups <- draft_subgroups()

      name_errors <- validate_subgroup_name(r_subgroup_name, subject_dataset, subject_filter_dataset_name)
      notify_conditions_and_early_out(name_errors$get_errors())

      errors <- new_error_list()
      if (r_subgroup_cat_num == 2) {
        json_subject_filter <- json_filter()
        filter_errors <- filter_info_from_json(dataset_list, json_subject_filter, filter_key_var)[["error_list"]]
        notify_and_early_out(!filter_errors$any_has_class(FC$ERRORS$FILTER_IS_NA$class), "Filter is not ready")
        # A state that does not apply, e.g. restored from another dataset list, is refused with its own errors
        notify_conditions_and_early_out(filter_errors$get_errors())

        r_true_label <- if (checkmate::test_string(input[[get_cat_label_id(1)]], min.chars = 1)) {
          input[[get_cat_label_id(1)]]
        } else {
          "TRUE"
        }
        r_false_label <- if (checkmate::test_string(input[[ID_SG$LABEL_OTHERS]], min.chars = 1)) {
          input[[ID_SG$LABEL_OTHERS]]
        } else {
          "FALSE"
        }

        cat_labels <- c(r_true_label, r_false_label)
        cat_filters <- c(json_subject_filter)

        if (!errors$any()) {
          new_subgroup <- list(
            label = r_subgroup_label,
            cat_labels = cat_labels,
            cat_filters = cat_filters
          )
        } else {
          new_subgroup <- NULL
        }
      } else if (r_subgroup_cat_num > 2) {
        cat_labels <- vector(mode = "character", length = r_subgroup_cat_num)
        cat_filters <- vector(mode = "character", length = r_subgroup_cat_num - 1)
        r_cat_assignments <- cat_assignments()

        for (idx in seq_len(r_subgroup_cat_num - 1)) {
          cat_label <- input[[get_cat_label_id(idx)]]
          if (!checkmate::test_string(cat_label, min.chars = 1)) {
            errors$push(sprintf("No label for category %d", idx))
          }

          cat_assign <- r_cat_assignments[[idx]]
          if (!checkmate::test_string(cat_assign, min.chars = 1)) {
            errors$push(sprintf("No filter assignment for category %d", idx))
          }

          cat_labels[[idx]] <- cat_label
          cat_filters[[idx]] <- cat_assign
        }

        r_others_label <- input[[ID_SG$LABEL_OTHERS]]
        if (!checkmate::test_string(r_others_label, min.chars = 1)) {
          errors$push("No label for last category")
        }

        cat_labels[[length(cat_labels)]] <- r_others_label

        if (!errors$any()) {
          new_subgroup <- list(
            label = r_subgroup_label,
            cat_labels = cat_labels,
            cat_filters = cat_filters
          )
        } else {
          new_subgroup <- NULL
        }
      }

      notify_conditions_and_early_out(errors$get_errors())

      new_subgroups <- current_subgroups
      new_subgroups[[r_subgroup_name]] <- new_subgroup
      # Only the new subgroup: subgroups are applied independently of each other, and an existing one may not apply
      # to the current data (e.g. it was created on another dataset list), which must not block adding this one
      apply_check <- apply_subgroups(
        dataset_list,
        subject_filter_dataset_name,
        filter_key_var,
        new_subgroups[r_subgroup_name]
      )

      notify_conditions_and_early_out(apply_check[["error_list"]]$get_errors())

      draft_subgroups(new_subgroups)

      for (idx in seq_len(r_subgroup_cat_num - 1)) {
        shiny::updateTextInput(session = session, inputId = get_cat_label_id(idx), value = "")
      }
      shiny::updateTextInput(session = session, inputId = ID_SG$LABEL_OTHERS, value = "")
      shiny::updateTextInput(session = session, inputId = ID_SG$SUBGROUP_NAME, value = "")
      shiny::updateTextInput(session = session, inputId = ID_SG$SUBGROUP_LABEL, value = "")

      cat_assignments(DEFAULT_CAT_ASSIGNMENTS)
    })

    #TODO: Export relevant values
    shiny::exportTestValues(
      subgroups = requested_subgroups,
      draft_subgroups = draft_subgroups
    )

    res <- list(
      subgroups = requested_subgroups,
      # Read-only, `app_server_()` warns about unapplied changes when switching the dataset list
      draft_subgroups = shiny::reactive(draft_subgroups())
    )

    return(res)
  }
  shiny::moduleServer(id, mod)
}
