from_char_vars_to_factor_vars_dataset <- function(dataset) {
  # nolintr
  var_names <- names(dataset)
  r <- dataset
  for (var_name in var_names) {
    var <- dataset[[var_name]]
    lbl <- attr(var, "label")
    if (is.character(var)) {
      r[[var_name]] <- factor(var)
      if (!is.null(lbl)) {
        attr(r[[var_name]], "label") <- lbl
      }
    }
  }
  r
}

#' @describeIn odg_exported_functions Turn the character columns of every dataset into factors, keeping their
#'   labels. Returns `dataset_list` with character columns as factors.
#' @export
from_char_vars_to_factor_vars_dataset_list <- function(dataset_list) {
  # nolintr
  dataset_names <- names(dataset_list)
  for (dataset_name in dataset_names) {
    dataset <- dataset_list[[dataset_name]]
    factored_dataset <- from_char_vars_to_factor_vars_dataset(dataset)
    dataset_list[[dataset_name]] <- factored_dataset
  }
  dataset_list
}

decorate_from_char_vars_to_factor_vars_dataset_list <- function(f) {
  # nolintr
  function() {
    from_char_vars_to_factor_vars_dataset_list(f())
  }
}

from_char_vars_to_factor_vars_dataset_lists <- function(dataset_lists) {
  # nolintr
  lapply(dataset_lists, function(d) {
    if (is.function(d)) {
      decorate_from_char_vars_to_factor_vars_dataset_list(d)
    } else if (is.list(d)) {
      from_char_vars_to_factor_vars_dataset_list(d)
    } else {
      stop("Unknown type")
    }
  })
}

decorate_from_grouped_tbl_to_df_dataset_list <- function(f) {
  # nolintr
  function() {
    from_grouped_tbl_to_df_dataset_list(f())
  }
}

#' @describeIn odg_exported_functions Ungroup every dataset, possibly a grouped tibble, into a plain data.frame,
#'   keeping its attributes. Returns `dataset_list` with every dataset an ungrouped data.frame.
#' @export
from_grouped_tbl_to_df_dataset_list <- function(dataset_list) {
  dataset_names <- names(dataset_list)
  for (dataset_name in dataset_names) {
    d <- dataset_list[[dataset_name]]
    attrs <- attributes(d)
    attrs <- attrs[setdiff(names(attrs), c("names", "row.names", "class", "groups"))]

    d <- dplyr::ungroup(d)
    d <- as.data.frame(d)
    attributes(d)[names(attrs)] <- attrs
    d

    dataset_list[[dataset_name]] <- d
  }
  dataset_list
}

from_grouped_tbl_to_df_dataset_lists <- function(dataset_lists) {
  # nolintr
  lapply(dataset_lists, function(d) {
    if (is.function(d)) {
      decorate_from_grouped_tbl_to_df_dataset_list(d)
    } else if (is.list(d)) {
      from_grouped_tbl_to_df_dataset_list(d)
    } else {
      stop("Unknown type")
    }
  })
}

#' @describeIn odg_exported_functions Prepare a loaded dataset list as the app uses it in a session, character
#'   columns as factors, every dataset an ungrouped data.frame, with its date range and name. Returns `dataset_list`
#'   prepared.
#' @param dataset_list_name `[character(1)]` Name of the dataset list in the app.
#' @export
prepare_dataset_list <- function(dataset_list, dataset_list_name) {
  # `run_app()` already converts the dataset lists of the app, the document needs it as it loads them with `load_fn`.
  # On a converted dataset list it copies no data and takes about a millisecond
  dataset_list <- from_char_vars_to_factor_vars_dataset_list(dataset_list)
  dataset_list <- from_grouped_tbl_to_df_dataset_list(dataset_list)
  dataset_list <- add_date_range(dataset_list)
  attr(dataset_list, "dataset_list_name") <- dataset_list_name
  dataset_list
}

cache_dataset_list_function <- function(dataset_lists) {
  last_dataset_list_index_requested <- 0L
  last_dataset_list_returned <- NULL

  local_dataset_lists <- dataset_lists

  dataset_list_single_element_cache <- function(dataset_list_idx) {
    if (dataset_list_idx != last_dataset_list_index_requested) {
      last_dataset_list_returned <<- local_dataset_lists[[dataset_list_idx]]()
    }
    last_dataset_list_index_requested <<- dataset_list_idx
    return(last_dataset_list_returned)
  }

  for (idx in seq_along(dataset_lists)) {
    dataset_list <- dataset_lists[[idx]]
    if (is.function(dataset_list)) {
      dataset_lists[[idx]] <- local({
        local_idx <- idx
        function() dataset_list_single_element_cache(local_idx)
      })
    }
  }

  return(dataset_lists)
}
