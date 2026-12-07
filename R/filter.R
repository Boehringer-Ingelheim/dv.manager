toJSON <- function(x) unclass(jsonlite::toJSON(x))
fromJSON <- function(x) jsonlite::fromJSON(x, simplifyVector = TRUE, simplifyDataFrame = FALSE)
as_scalar <- jsonlite::unbox
serialize_filter_data_to_client_bin64 <- function(x) {
  fd <- get_filter_data_dataset_lists(x)
  bin <- binary_serialize_filter_data_C(fd)
  ..t$add_period("jsonlite::base64_enc(bin)", TRUE)
  enc <- jsonlite::base64_enc(bin)
  ..t$add_period("jsonlite::base64_enc(bin)", FALSE)
  enc
}

deserialize_filter_state_from_client <- function(x) {
  jsonlite::parse_json(x, simplifyVector = TRUE, simplifyDataFrame = FALSE)
}

FC <- poc(
  KIND = poc(
    CATEGORICAL = "categorical",
    NUMERICAL = "numerical",
    DATE = "date",
    UNKNOWN = "unknown"
  ),
  FDF = poc(
    # Filter Data Field
    DATASET_LISTS = 1,
    NAME = 1,
    DATASET_LIST = 2,
    LABEL = 2,
    NROW = 3,
    VARIABLES = 4,
    CLASS = 3,
    KIND = 4,
    NA_COUNT = 5,
    VALUE = 6,
    COUNT = 7,
    MIN = 6,
    MAX = 7,
    DENSITY = 8,
    MSG = "msg" # Unused?
  ),
  FE = poc(
    F = poc(
      NAME = "name",
      KIND = "kind",
      OPERATION = "operation",
      CHILDREN = "children",
      INCLUDE_NA = "include_NA",
      DATASET = "dataset",
      VARIABLE = "variable",
      VALUES = "values",
      MIN = "min",
      MAX = "max"
    ),
    OP = poc(
      OPERATION = "filter",
      SUBSET = "select_subset",
      RANGE = "select_range",
      DATE = "select_date"
    ),
    COMB = poc(
      OPERATION = "row_operation",
      AND = "and",
      OR = "or",
      NOT = "not"
    )
  ),
  SFE = poc(
    F = poc(NAME = "name", KIND = "kind", OPERATION = "operation", CHILDREN = "children"),
    COMB = poc(
      OPERATION = "set_operation",
      UNION = "union",
      INTERSECT = "intersect",
      COMPLEMENT = "complement"
    )
  ),
  ERRORS = poc(
    FILTER_IS_NA = list(
      class = "FILTER_IS_NA",
      message = "Filter is not ready or has no data"
    ),
    UNFILTERED_DATASET_LIST_NAME_FILTER_DATASET_LIST_NAME_MISMATCH = list(
      class = "UNFILTERED_DATASET_LIST_NAME_FILTER_DATASET_LIST_NAME_MISMATCH",
      message = "Mismatch between unfiltered dataset list name and filter dataset list name"
    ),
    GENERIC_FILTER_APPLICATION = list(
      class = "GENERIC_FILTER_APPLICATION",
      message = NA
    )
  ),
  PRECOMPUTED_FILTER_DATA = "..precomputed_filter_data.."
)


#' Kind of filter the filter offers for a column
#'
#' @param x `[vector]` Column.
#' @return `[character(1)]` One of `FC$KIND`.
#' @details Logical columns are categorical. A classed numeric for which `is.numeric()` is `FALSE` (`difftime`) and
#'   `POSIXlt` are unknown.
#' @keywords internal
#' @noRd
get_filter_kind <- function(x) {
  if (is.character(x) || is.factor(x) || is.logical(x)) {
    FC$KIND$CATEGORICAL
  } else if (is.numeric(x)) {
    FC$KIND$NUMERICAL
  } else if (inherits(x, "POSIXct") || inherits(x, "Date")) {
    FC$KIND$DATE
  } else {
    FC$KIND$UNKNOWN
  }
}

#' Assert that a filtered column is of the kind its filter operation needs
#'
#' @param x `[vector]` Column.
#' @param kind `[character(1)]` One of `FC$KIND`.
#' @param dataset_name,variable `[character(1)]` Dataset and column, for the message.
#' @keywords internal
#' @noRd
assert_filter_kind <- function(x, kind, dataset_name, variable) {
  assert(
    get_filter_kind(x) == kind,
    sprintf(
      "data[['%s']] col `%s` is not a %s column, it is of class `%s`",
      dataset_name,
      variable,
      kind,
      class(x)[[1]]
    )
  )
}

get_single_filter_data_operations <- local({
  operations <- list()

  FDF <- FC$FDF
  K <- FC$KIND
  operations[[K$CATEGORICAL]] <- function(var, var_name) {
    # Logical is treated as a factor in the client
    if (is.logical(var)) {
      var <- factor(var)
    }

    l <- vector(mode = "list", length = 7)
    l[[FDF$NAME]] <- var_name
    l[[FDF$LABEL]] <- attr(var, "label") %||% l[[FDF$NAME]] # FIXME: This is done to maintain the same behavior as jsonlite. Should be reviewed with the js code that uses labels
    l[[FDF$CLASS]] <- class(var)[[1]]
    l[[FDF$KIND]] <- K$CATEGORICAL

    if (is.character(var)) {
      var <- factor(var)
    }
    C <- count_factor_C(var)
    l[[FDF$NA_COUNT]] <- C[[1]]

    if (length(C) > 1) {
      C <- C[2:length(C)]
      names(C) <- levels(var)
      C <- sort(C, decreasing = TRUE)
      l[[FDF$COUNT]] <- unname(C)
      l[[FDF$VALUE]] <- names(C)
    } else {
      l[[FDF$COUNT]] <- integer(0)
      l[[FDF$VALUE]] <- character(0)
    }
    return(l)
  }

  operations[[K$NUMERICAL]] <- function(var, var_name) {
    l <- vector(mode = "list", length = 8)
    l[[FDF$NAME]] <- var_name
    l[[FDF$LABEL]] <- attr(var, "label") %||% l[[FDF$NAME]] # FIXME: This is done to maintain the same behavior as jsonlite. Should be reviewed with the js code that uses labels
    l[[FDF$CLASS]] <- class(var)[[1]]

    var <- as.numeric(var)
    max_min_na <- max_min_count_na_C(var)
    l[[FDF$KIND]] <- K$NUMERICAL
    l[[FDF$NA_COUNT]] <- max_min_na[[3]]

    l[[FDF$MIN]] <- max_min_na[[2]]
    l[[FDF$MAX]] <- max_min_na[[1]]

    if (length(var) > 0 && has_finite_C(var) && l[[FDF$NA_COUNT]] != length(var)) {
      hist_info <- graphics::hist(var, plot = FALSE)
    } else {
      hist_info <- list(density = numeric(0))
    }

    l[[FDF$DENSITY]] <- hist_info[["density"]]
    return(l)
  }

  operations[[K$DATE]] <- function(var, var_name) {
    l <- vector(mode = "list", length = 7)
    l[[FDF$NAME]] <- var_name
    l[[FDF$LABEL]] <- attr(var, "label") %||% l[[FDF$NAME]] # FIXME: This is done to maintain the same behavior as jsonlite. Should be reviewed with the js code that uses labels
    l[[FDF$CLASS]] <- class(var)[[1]]

    if (inherits(var, "POSIXct")) {
      var <- as.Date(var)
    }

    var <- as.numeric(var)
    inf_date <- Inf
    minus_inf_date <- -Inf

    l[[FDF$KIND]] <- K$DATE
    l[[FDF$NA_COUNT]] <- sum(is.na(var))
    na_clean_var <- var[!is.na(var)]

    l[[FDF$MIN]] <- min(inf_date, na_clean_var, na.rm = TRUE)
    l[[FDF$MAX]] <- max(minus_inf_date, na_clean_var, na.rm = TRUE)
    return(l)
  }
  operations[[K$UNKNOWN]] <- function(var, var_name) {
    l <- vector(mode = "list", length = 5)
    l[[FDF$NAME]] <- var_name
    l[[FDF$LABEL]] <- attr(var, "label") %||% l[[FDF$NAME]] # FIXME: This is done to maintain the same behavior as jsonlite. Should be reviewed with the js code that uses labels
    l[[FDF$CLASS]] <- class(var)[[1]]

    l[[FDF$KIND]] <- K$UNKNOWN
    l[[FDF$NA_COUNT]] <- NA_integer_
    return(l)
  }

  operations
})

get_single_filter_data <- function(dataset) {
  nm_var <- names(dataset)
  n_var <- length(nm_var)
  res <- vector(mode = "list", length = n_var)

  FDF <- FC$FDF

  used_precomputed <- character(length(n_var))
  n_used_precomputed <- 0
  not_used_precomputed <- character(length(n_var))
  n_not_used_precomputed <- 0

  precomputed_data <- attr(dataset, FC$PRECOMPUTED_FILTER_DATA)
  found_precomputed <- !is.null(precomputed_data)

  for (idx in seq_len(n_var)) {
    if (
      found_precomputed &&
        idx <= length(precomputed_data) &&
        identical(precomputed_data[[idx]][[FDF$NAME]], nm_var[[idx]])
    ) {
      n_used_precomputed <- n_used_precomputed + 1
      used_precomputed[[n_used_precomputed]] <- nm_var[[idx]]

      l <- precomputed_data[[idx]]
    } else {
      n_not_used_precomputed <- n_not_used_precomputed + 1
      not_used_precomputed[[n_not_used_precomputed]] <- nm_var[[idx]]

      var <- dataset[[idx]]
      kind <- get_filter_kind(var)

      l <- get_single_filter_data_operations[[kind]](var, nm_var[[idx]])
    }

    res[[idx]] <- l
  }

  log_inform(paste(
    "Pre computed data found for",
    paste0("`", used_precomputed[seq_len(n_used_precomputed)], "`", collapse = ",")
  ))
  log_inform(paste(
    "Pre computed data not found for",
    paste0("`", not_used_precomputed[seq_len(n_not_used_precomputed)], "`", collapse = ",")
  ))
  return(res)
}

get_filter_data_dataset_lists <- function(dataset_lists) {
  ..t$add_period("get_filter_data_dataset_lists", TRUE)
  on.exit(..t$add_period("get_filter_data_dataset_lists", FALSE), add = TRUE)
  FDF <- FC$FDF

  nm_dataset_list <- names(dataset_lists)
  n_dataset_list <- length(nm_dataset_list)
  res <- vector(mode = "list", length = n_dataset_list)
  for (idx in seq_len(n_dataset_list)) {
    current_dataset_list <- dataset_lists[[idx]]
    current_dataset_list_name <- nm_dataset_list[[idx]]

    res[[idx]] <- vector(mode = "list", length = 2)
    res[[idx]][[FDF$NAME]] <- current_dataset_list_name
    res[[idx]][[FDF$DATASET_LIST]] <- get_filter_data_dataset_list(current_dataset_list)
  }

  return(list(res))
}

get_filter_data_dataset_list <- function(dataset_list) {
  ..t$add_period("get_filter_data_dataset_list", TRUE)
  on.exit(..t$add_period("get_filter_data_dataset_list", FALSE), add = TRUE)
  FDF <- FC$FDF

  nm_datasets <- names(dataset_list)
  lbl_datasets <- get_lbls_robust(dataset_list)
  n_datasets <- length(nm_datasets)
  res <- vector(mode = "list", length = n_datasets)
  for (idx in seq_len(n_datasets)) {
    current_dataset <- dataset_list[[idx]]
    current_dataset_name <- nm_datasets[[idx]]
    current_lbl <- lbl_datasets[[idx]]

    res[[idx]] <- vector(mode = "list", length = 4)
    res[[idx]][[FDF$NAME]] <- current_dataset_name
    res[[idx]][[FDF$LABEL]] <- current_lbl
    res[[idx]][[FDF$NROW]] <- nrow(current_dataset)
    ..t$add_period(sprintf("get_single_filter_data (%s)", current_dataset_name), TRUE)

    # Datasets may change because additional may be added (subgrouping)
    # Adding columns loses attributes, therefore FC$PRECOMPUTED_FILTER_DATA cannot be attached to dataset itself
    # Ideally they should be attached to the dataset, and not the dataset list
    # Meanwhile we attach them here the dataset

    attr(current_dataset, FC$PRECOMPUTED_FILTER_DATA) <- attr(
      dataset_list,
      FC$PRECOMPUTED_FILTER_DATA
    )[[idx]][[FDF$VARIABLES]]

    res[[idx]][[FDF$VARIABLES]] <- get_single_filter_data(current_dataset)

    ..t$add_period(sprintf("get_single_filter_data (%s)", current_dataset_name), FALSE)
  }

  return(res)
}

attach_computed_filter_data_as_attribute <- function(dataset_lists) {
  for (idx in seq_along(dataset_lists)) {
    dsl <- dataset_lists[[idx]]
    if (!is.function(dsl)) {
      log_inform(paste("Attaching filter data to", names(dataset_lists)[[idx]]))
      filter_data <- get_filter_data_dataset_list(dataset_lists[[idx]])
    } else {
      log_inform(paste("Skipping attaching filter data to", names(dataset_lists)[[idx]]))
      filter_data <- NULL
    }

    attr(dataset_lists[[idx]], FC$PRECOMPUTED_FILTER_DATA) <- filter_data
  }

  dataset_lists
}

subject_filter_operations <- local({
  # Operations partially matches each other and (y4BQ)

  actions <- list(set_operation = list(), filter = list(), row_operation = list())

  actions[[FC$SFE$COMB$OPERATION]][[FC$SFE$COMB$UNION]] <- function(
    dataset_list,
    filter_element,
    sbj_var,
    complete_subject_list
  ) {
    children <- filter_element[["children"]]
    subjects <- character(0)
    assert(length(children) > 0, "`union` operation requires at least one child")
    dataset_list_lvls <- rep_len(list(list(lvls = list())), length = length(dataset_list))
    names(dataset_list_lvls) <- names(dataset_list)

    for (child in children) {
      processed_element <- process_subject_filter_element(dataset_list, child, sbj_var, complete_subject_list)
      subjects <- union(subjects, processed_element[["subjects"]])

      child_dataset_list_lvls <- processed_element[["dataset_list_lvls"]]
      for (dataset_name in names(child_dataset_list_lvls)) {
        dataset_lvls <- dataset_list_lvls[[dataset_name]][["lvls"]]
        child_dataset_lvls <- child_dataset_list_lvls[[dataset_name]][["lvls"]]
        relevant_factors <- names(child_dataset_lvls)
        for (fct in relevant_factors) {
          dataset_lvls[[fct]] <- union(dataset_lvls[[fct]], child_dataset_lvls[[fct]])
        }
        dataset_list_lvls[[dataset_name]][["lvls"]] <- dataset_lvls
      }
    }
    return(list(subjects = subjects, dataset_list_lvls = dataset_list_lvls))
  }

  actions[[FC$SFE$COMB$OPERATION]][[FC$SFE$COMB$INTERSECT]] <- function(
    dataset_list,
    filter_element,
    sbj_var,
    complete_subject_list
  ) {
    children <- filter_element[["children"]]
    subjects <- complete_subject_list
    assert(length(children) > 0, "`intersect` operation requires at least one child")
    dataset_list_lvls <- rep_len(list(list(lvls = list())), length = length(dataset_list))
    names(dataset_list_lvls) <- names(dataset_list)

    for (child in children) {
      processed_element <- process_subject_filter_element(dataset_list, child, sbj_var, complete_subject_list)
      subjects <- intersect(subjects, processed_element[["subjects"]])

      child_dataset_list_lvls <- processed_element[["dataset_list_lvls"]]
      for (dataset_name in names(child_dataset_list_lvls)) {
        dataset_lvls <- dataset_list_lvls[[dataset_name]][["lvls"]]
        child_dataset_lvls <- child_dataset_list_lvls[[dataset_name]][["lvls"]]
        relevant_factors <- names(child_dataset_lvls)
        for (fct in relevant_factors) {
          dataset_lvls[[fct]] <- intersect(
            dataset_lvls[[fct]] %||% levels(dataset_list[[dataset_name]][[fct]]),
            child_dataset_lvls[[fct]]
          )
        }
        dataset_list_lvls[[dataset_name]][["lvls"]] <- dataset_lvls
      }
    }

    return(list(subjects = subjects, dataset_list_lvls = dataset_list_lvls))
  }

  actions[[FC$SFE$COMB$OPERATION]][[FC$SFE$COMB$COMPLEMENT]] <- function(
    dataset_list,
    filter_element,
    sbj_var,
    complete_subject_list
  ) {
    children <- filter_element[["children"]]
    assert(length(children) == 1, "`complement` operation requires exactly one child")
    processed_element <- process_subject_filter_element(dataset_list, children[[1]], sbj_var, complete_subject_list)
    subjects <- setdiff(complete_subject_list, processed_element[["subjects"]])
    dataset_list_lvls <- rep_len(list(list(lvls = list())), length = length(dataset_list))
    names(dataset_list_lvls) <- names(dataset_list)

    child_dataset_list_lvls <- processed_element[["dataset_list_lvls"]]
    for (dataset_name in names(child_dataset_list_lvls)) {
      dataset_lvls <- dataset_list_lvls[[dataset_name]][["lvls"]]
      child_dataset_lvls <- child_dataset_list_lvls[[dataset_name]][["lvls"]]
      relevant_factors <- names(child_dataset_lvls)
      for (fct in relevant_factors) {
        dataset_lvls[[fct]] <- setdiff(
          levels(dataset_list[[dataset_name]][[fct]]),
          child_dataset_lvls[[fct]] %||% levels(dataset_list[[dataset_name]][[fct]])
        )
      }
      dataset_list_lvls[[dataset_name]][["lvls"]] <- dataset_lvls
    }

    return(list(subjects = subjects, dataset_list_lvls = dataset_list_lvls))
  }

  actions[[FC$FE$OP$OPERATION]] <- function(dataset_list, filter_element, sbj_var) {
    processed_element <- process_dataset_filter_element(dataset_list, filter_element)
    mask <- processed_element[["mask"]]
    dataset <- processed_element[["dataset"]]
    subjects <- as.character(dataset_list[[dataset]][[sbj_var]][mask])

    dataset_list_lvls <- rep_len(list(list(lvls = list())), length = length(dataset_list))
    names(dataset_list_lvls) <- names(dataset_list)
    dataset_lvls <- processed_element[["lvls"]]
    dataset_name <- processed_element[["dataset"]]
    dataset_list_lvls[[dataset_name]][["lvls"]] <- dataset_lvls

    return(list(subjects = subjects, dataset_list_lvls = dataset_list_lvls))
  }

  actions[[FC$FE$COMB$OPERATION]] <- actions[["filter"]]

  actions
})

dataset_filter_operations <- local({
  # Operations partially matches each other and (y4BQ)

  actions <- list(row_operation = list(), filter = list())

  actions[[FC$FE$COMB$OPERATION]][[FC$FE$COMB$AND]] <- function(dataset_list, filter_element) {
    filter_dataset <- NA
    assert(length(filter_element[[FC$FE$F$CHILDREN]]) >= 1, "`and` operation requires at least one child")
    mask <- TRUE # Neutral element for &
    lvls <- list()
    for (child in filter_element[[FC$FE$F$CHILDREN]]) {
      processed_element <- process_dataset_filter_element(dataset_list, child)
      mask <- mask & processed_element[["mask"]]
      curr_lvls <- processed_element[["lvls"]]

      if (is.na(filter_dataset)) {
        filter_dataset <- processed_element[["dataset"]]
      } else {
        assert(processed_element[["dataset"]] == filter_dataset, "Filtering on the wrong dataset")
      }

      if (length(curr_lvls) > 0) {
        relevant_factors <- names(curr_lvls)
        for (fct in relevant_factors) {
          lvls[[fct]] <- intersect(
            lvls[[fct]] %||% levels(dataset_list[[filter_dataset]][[fct]]),
            curr_lvls[[fct]]
          )
        }
      }
    }
    return(list(mask = mask, dataset = filter_dataset, lvls = lvls))
  }

  actions[[FC$FE$COMB$OPERATION]][[FC$FE$COMB$OR]] <- function(dataset_list, filter_element) {
    filter_dataset <- NA
    assert(length(filter_element[[FC$FE$F$CHILDREN]]) >= 1, "`or` operation requires at least one child")

    mask <- FALSE # Neutral element for |
    lvls <- list()
    for (child in filter_element[[FC$FE$F$CHILDREN]]) {
      processed_element <- process_dataset_filter_element(dataset_list, child)
      mask <- mask | processed_element[["mask"]]
      curr_lvls <- processed_element[["lvls"]]
      if (is.na(filter_dataset)) {
        filter_dataset <- processed_element[[FC$FE$F$DATASET]]
      } else {
        assert(processed_element[[FC$FE$F$DATASET]] == filter_dataset, "Filtering on the wrong dataset")
      }
      if (length(curr_lvls) > 0) {
        # This should be an intersection of levels if levels are present for the same factor variable
        relevant_factors <- names(curr_lvls)
        for (fct in relevant_factors) {
          lvls[[fct]] <- union(lvls[[fct]], curr_lvls[[fct]])
        }
      }
    }

    return(list(mask = mask, dataset = filter_dataset, lvls = lvls))
  }

  actions[[FC$FE$COMB$OPERATION]][[FC$FE$COMB$NOT]] <- function(dataset_list, filter_element) {
    filter_dataset <- NA
    assert(length(filter_element[[FC$FE$F$CHILDREN]]) == 1, "`not` operation requires exactly one child")
    child <- filter_element[[FC$FE$F$CHILDREN]][[1]]
    processed_element <- process_dataset_filter_element(dataset_list, child)
    mask <- !processed_element[["mask"]]
    filter_dataset <- processed_element[[FC$FE$F$DATASET]]
    lvls <- list()
    curr_lvls <- processed_element[["lvls"]]
    relevant_factors <- names(curr_lvls)
    for (fct in relevant_factors) {
      lvls[[fct]] <- setdiff(
        levels(dataset_list[[filter_dataset]][[fct]]),
        curr_lvls[[fct]] %||% levels(dataset_list[[filter_dataset]][[fct]])
      )
    }
    return(list(mask = mask, dataset = filter_dataset, lvls = lvls))
  }

  actions[[FC$FE$OP$OPERATION]][[FC$FE$OP$SUBSET]] <- function(dataset_list, filter_element) {
    variable <- filter_element[[FC$FE$F$VARIABLE]]
    include_NA <- filter_element[[FC$FE$F$INCLUDE_NA]]
    filter_dataset <- filter_element[[FC$FE$F$DATASET]] # TODO: Change for name table
    assert(
      variable %in% names(dataset_list[[filter_dataset]]),
      sprintf("data[['%s']] does not contain col `%s`", filter_dataset, if (is.null(variable)) "NULL" else variable)
    )

    variable_values <- dataset_list[[filter_dataset]][[variable]]
    assert_filter_kind(variable_values, FC$KIND$CATEGORICAL, filter_dataset, variable)
    # Only factors carry levels
    is_factor <- is.factor(variable_values)

    # Logical are treated as factors
    if (is.logical(variable_values)) {
      variable_values <- factor(variable_values)
    }

    variable <- filter_element[[FC$FE$F$VARIABLE]]
    include_NA <- filter_element[[FC$FE$F$INCLUDE_NA]]
    values <- filter_element[[FC$FE$F$VALUES]]
    mask <- (variable_values %in% values) | (is.na(variable_values) & include_NA)
    if (is_factor) {
      # Drop the values in the filter that are not levels of the factor
      # If a filter state has a value a level of the column, it will be considered a level (it breaks conditions later
      # for example match_set_order)
      # This does not make sense as it can never be a level in the data
      # How they can get here, e.g, we create or save a bookmark for a column that has lvl_A, lvl_B and lvl_C
      # We create a filter that keeps A and B. We bookmark it, save it, etc. and switch to another dataset list that has
      # no level B (no level B, but it could be that it has no entry with level B but B is in the levels in that case
      # it is correct), if not intersected it will be stored as a lvl in lvls, and we will try to assign it later.
      lvls <- list(intersect(levels(variable_values), values))
      names(lvls) <- variable
    } else {
      lvls <- list()
    }
    return(list(mask = mask, dataset = filter_dataset, lvls = lvls))
  }

  actions[[FC$FE$OP$OPERATION]][[FC$FE$OP$RANGE]] <- function(dataset_list, filter_element) {
    variable <- filter_element[[FC$FE$F$VARIABLE]]
    operation <- filter_element[[FC$FE$F$OPERATION]]
    include_NA <- filter_element[[FC$FE$F$INCLUDE_NA]]
    filter_dataset <- filter_element[[FC$FE$F$DATASET]] # TODO: Change for name table
    assert(
      variable %in% names(dataset_list[[filter_dataset]]),
      sprintf("data[['%s']] does not contain col `%s`", filter_dataset, if (is.null(variable)) "NULL" else variable)
    )
    variable_values <- dataset_list[[filter_dataset]][[variable]]
    assert_filter_kind(variable_values, FC$KIND$NUMERICAL, filter_dataset, variable)

    max <- filter_element[[FC$FE$F$MAX]]
    min <- filter_element[[FC$FE$F$MIN]]
    assert(is.numeric(min) && is.numeric(max), "Max and min must be numerical")
    assert(min <= max, "min <= max")
    mask <- (((variable_values <= max) & (variable_values >= min)) & !is.na(variable_values)) |
      (is.na(variable_values) & include_NA)
    lvls <- list()
    return(list(mask = mask, dataset = filter_dataset, lvls = lvls))
  }

  actions[[FC$FE$OP$OPERATION]][[FC$FE$OP$DATE]] <- function(dataset_list, filter_element) {
    variable <- filter_element[[FC$FE$F$VARIABLE]]
    operation <- filter_element[[FC$FE$F$OPERATION]]
    include_NA <- filter_element[[FC$FE$F$INCLUDE_NA]]
    filter_dataset <- filter_element[[FC$FE$F$DATASET]] # TODO: Change for name table
    assert(
      variable %in% names(dataset_list[[filter_dataset]]),
      sprintf("data[['%s']] does not contain col `%s`", filter_dataset, if (is.null(variable)) "NULL" else variable)
    )
    variable_values <- dataset_list[[filter_dataset]][[variable]]
    assert_filter_kind(variable_values, FC$KIND$DATE, filter_dataset, variable)

    if (inherits(variable_values, "POSIXct")) {
      max <- as.POSIXct(filter_element[["max"]], "%Y-%m-%d")
      min <- as.POSIXct(filter_element[["min"]], "%Y-%m-%d")
    } else {
      max <- as.Date(filter_element[["max"]], "%Y-%m-%d")
      min <- as.Date(filter_element[["min"]], "%Y-%m-%d")
    }
    assert(min <= max, "min <= max")
    mask <- (((variable_values <= max) & (variable_values >= min)) & !is.na(variable_values)) |
      (is.na(variable_values) & include_NA)
    lvls <- list()
    return(list(mask = mask, dataset = filter_dataset, lvls = lvls))
  }

  actions
})

process_dataset_filter_element <- function(dataset_list, filter_element) {
  # TODO: replace dataset for dataset_name

  filter_element <- as_safe_list(filter_element)

  kind <- filter_element[[FC$FE$F$KIND]]
  operation <- filter_element[[FC$FE$F$OPERATION]]

  if (!kind %in% names(dataset_filter_operations)) {
    stop(paste0("Kind unknown: `", kind, "`"))
  }
  if (!operation %in% names(dataset_filter_operations[[kind]])) {
    stop(paste0("Operation unknown: `", operation, "`"))
  }

  res <- dataset_filter_operations[[kind]][[operation]](dataset_list, filter_element)
  return(res)
}

process_subject_filter_element <- function(dataset_list, filter_element, sbj_var, complete_subject_list) {
  filter_element <- as_safe_list(filter_element)
  kind <- filter_element[[FC$SFE$F$KIND]]
  operation <- filter_element[[FC$SFE$F$OPERATION]]

  if (!kind %in% names(subject_filter_operations)) {
    stop(paste0("Kind unknown: `", kind, "`"))
  }
  if (!operation %in% names(subject_filter_operations[[kind]]) && !kind %in% c("row_operation", "filter")) {
    stop(paste0("Operation unknown: `", operation, "`"))
  }

  # TODO: This if statement breaks the intention of the upper code of removing ifs. Not relevant now.
  if (!kind %in% c(FC$FE$COMB$OPERATION, FC$FE$OP$OPERATION)) {
    subject_filter_info <- subject_filter_operations[[kind]][[operation]](
      dataset_list,
      filter_element,
      sbj_var,
      complete_subject_list
    )
  } else {
    subject_filter_info <- subject_filter_operations[[kind]](dataset_list, filter_element, sbj_var)
  }

  return(subject_filter_info)
}

create_dataset_filter_info <- function(dataset_list, dataset_filter) {
  # Code partially matches  (cdU0)
  datasets_filter <- as_safe_list(dataset_filter)

  filter_info <- list()

  for (dataset_filter_child in datasets_filter[[FC$FE$F$CHILDREN]]) {
    kind <- dataset_filter_child[[FC$FE$F$KIND]]
    name <- dataset_filter_child[[FC$FE$F$NAME]]
    assert(!(name %in% names(filter_info)), "a dataset can only appear once inside dataset_filters")
    assert(name %in% names(dataset_list), "dataset is not inside dataset_list")
    assert(kind == "dataset", "dataset_filters children can only be of kind `dataset`")
    if (length(dataset_filter_child[[FC$FE$F$CHILDREN]]) == 1) {
      processed_element <- process_dataset_filter_element(dataset_list, dataset_filter_child[["children"]][[1]])
      assert(processed_element[["dataset"]] == name, "Filter on the wrong dataset")
      filter_info[[name]][["mask"]] <- processed_element[["mask"]]
      filter_info[[name]][["lvls"]] <- processed_element[["lvls"]]
    } else if (length(dataset_filter_child[[FC$FE$F$CHILDREN]]) == 0) {
      filter_info[[name]][["mask"]] <- rep_len(TRUE, nrow(dataset_list[[name]]))
      filter_info[[name]][["lvls"]] <- list()
    } else {
      assert(FALSE, "`datasets_filter` cannot contain more than children")
    }
  }

  # Returned this way so it can has the same structure as the subject_filter_info
  return(list(filter_info = filter_info))
}

create_subject_filter_info <- function(dataset_list, subject_filter, subj_var) {
  # Code partially matches  (cdU0)
  subject_filter <- as_safe_list(subject_filter)
  complete_subject_list <- character(0)

  for (current_dataset in dataset_list) {
    assert(subj_var %in% names(current_dataset), paste("subj_var not present"))
    complete_subject_list <- union(complete_subject_list, as.character(unique(current_dataset[[subj_var]])))
  }

  subject_filter_info <- list(
    subjects = complete_subject_list,
    dataset_list_lvls = stats::setNames(
      rep(list(list(lvls = list())), length(dataset_list)),
      names(dataset_list)
    ),
    filter_info = stats::setNames(
      rep(list(list(mask = NA)), length(dataset_list)),
      names(dataset_list)
    )
  )

  children <- subject_filter[[FC$SFE$F$CHILDREN]]
  assert(length(children) < 2, "subject filter must have 0 or 1 child")

  if (length(children) > 0) {
    subject_filter_info <- process_subject_filter_element(dataset_list, children[[1]], subj_var, complete_subject_list)
  }

  for (current_ds_name in names(dataset_list)) {
    current_mask <- dataset_list[[current_ds_name]][[subj_var]] %in% subject_filter_info[["subjects"]]
    current_lvls <- subject_filter_info[["dataset_list_lvls"]][[current_ds_name]][["lvls"]]
    subject_filter_info[["filter_info"]][[current_ds_name]][["mask"]] <- current_mask
    subject_filter_info[["filter_info"]][[current_ds_name]][["lvls"]] <- current_lvls
  }
  subject_filter_info[["dataset_list_lvls"]] <- NULL

  return(subject_filter_info)
}

# Can be expanded to combine arbitrary filters, not necessarily just these two.
#' @describeIn odg_exported_functions Combine subject- and dataset-level filter results into one filter_info.
#'   Returns `list(result = list(subjects =, filter_info =), error_list =)`.
#' @param filter_info_sep `list(result = list(subject =, dataset =), error_list =)`, as returned by
#'   `get_filter_info_sep()`.
#' @export
merge_filter_info <- function(filter_info_sep) {
  if (filter_info_sep[["error_list"]]$any()) {
    return(
      list(result = NULL, error_list = filter_info_sep[["error_list"]])
    )
  }

  #TODO: Review filter_info subtrees mess

  subject_filter_info <- filter_info_sep[["result"]][["subject"]]
  dataset_filter_info <- filter_info_sep[["result"]][["dataset"]]

  res <- list()
  res[["subjects"]] <- subject_filter_info[["subjects"]]
  res[["filter_info"]] <- subject_filter_info[["filter_info"]]

  for (dataset_name in union(
    names(subject_filter_info[["filter_info"]]),
    names(dataset_filter_info[["filter_info"]])
  )) {
    if (dataset_name %in% names(subject_filter_info[["filter_info"]])) {
      subject_mask <- subject_filter_info[["filter_info"]][[dataset_name]][["mask"]]
    } else {
      subject_mask <- TRUE
    }

    if (dataset_name %in% names(dataset_filter_info[["filter_info"]])) {
      dataset_mask <- dataset_filter_info[["filter_info"]][[dataset_name]][["mask"]]
    } else {
      dataset_mask <- TRUE
    }

    res_mask <- subject_mask & dataset_mask
    res[["filter_info"]][[dataset_name]][["mask"]] <- res_mask

    subject_lvls <- subject_filter_info[["filter_info"]][[dataset_name]][["lvls"]]
    dataset_lvls <- dataset_filter_info[["filter_info"]][[dataset_name]][["lvls"]]
    res_lvls <- list()

    for (variable in union(names(subject_lvls), names(dataset_lvls))) {
      if (length(names(subject_lvls)) > 0 && variable %in% names(subject_lvls)) {
        var_subject_lvls <- subject_lvls[[variable]]
      } else {
        var_subject_lvls <- dataset_lvls[[variable]]
      }

      if (length(names(dataset_lvls)) > 0 && variable %in% names(dataset_lvls)) {
        var_dataset_lvls <- dataset_lvls[[variable]]
      } else {
        var_dataset_lvls <- subject_lvls[[variable]]
      }

      # Unions as it is the most conservative, in case subject reduces the number and another filter specifically
      # augments it

      res_lvls[[variable]] <- union(var_subject_lvls, var_dataset_lvls)
    }
    res[["filter_info"]][[dataset_name]][["lvls"]] <- res_lvls
  }

  return(
    list(result = res, error_list = new_error_list())
  )
}

apply_filter_info <- function(dataset_list, dataset_filter_info) {
  filtered_dataset_list <- dataset_list
  filter_info <- as_safe_list(dataset_filter_info[["filter_info"]])
  for (current_dataset_name in names(filter_info)) {
    current_mask <- filter_info[[current_dataset_name]][["mask"]]
    current_lvls <- filter_info[[current_dataset_name]][["lvls"]]
    current_filtered_dataset <- filtered_dataset_list[[current_dataset_name]]
    lbls <- get_lbls(current_filtered_dataset)
    filtered_dataset <- current_filtered_dataset[current_mask, , drop = FALSE]

    for (var_name in names(current_lvls)) {
      unfiltered_var <- dataset_list[[current_dataset_name]][[var_name]]
      all_possible_lvls <- levels(unfiltered_var)

      filtered_var <- filtered_dataset[[var_name]]
      present_lvls <- levels(droplevels(filtered_var))

      # Applying lvls have the following side case
      # - A factor level may be filtered out using a filter, therefore the lvl should be dropped
      # BUT another filter with an operation, or, may reintroduce a row with a lvl that is supposed to be dropped
      # Therefore we force all levels present in the variable to not be dropped
      new_lvls <- union(present_lvls, current_lvls[[var_name]])

      new_lvls <- match_set_order(all_possible_lvls, new_lvls)
      filtered_dataset[[var_name]] <- factor(filtered_dataset[[var_name]], new_lvls)
    }

    filtered_dataset_list[[current_dataset_name]] <- set_lbls(filtered_dataset, lbls)
  }
  return(filtered_dataset_list)
}

match_set_order <- function(reference, values) {
  assert(all(values %in% reference), "All values must be contained in reference")
  aligned <- intersect(reference, values)
  aligned
}

apply_filter_info_to_dataset_list <- (function(
  dataset_list,
  filter_info,
  dataset_names = names(dataset_list)
) {
  res <- list(result = NULL, error_list = NULL)
  dataset_list_subset <- as_safe_list(dataset_list)[dataset_names]
  filter_info_subset <- as_safe_list(filter_info)
  filter_info_subset[["result"]][["filter_info"]] <- filter_info_subset[["result"]][["filter_info"]][dataset_names]

  if (filter_info_subset[["error_list"]]$any()) {
    return(list(result = dataset_list_subset, error_list = filter_info_subset[["error_list"]]))
  } else {
    error_list <- new_error_list()
    fd <- dataset_list_subset

    fd <- tryCatch(
      {
        apply_filter_info(dataset_list_subset, filter_info_subset[["result"]])
      },
      error = function(e) {
        error <- FC$ERRORS$GENERIC_FILTER_APPLICATION
        error$message <- paste("Filter not applied. Error found:\n", e[["message"]])
        error_list$push(error)
        dataset_list_subset
      }
    )
    res <- list(result = fd, error_list = error_list)

    return(res)
  }
}) |>
  shiny::maskReactiveContext()

#' @describeIn odg_exported_functions Resolve subject- and dataset-level filter results for a dataset list, which must
#'   carry a `dataset_list_name` attribute. Returns `list(result = list(subject =, dataset =) or NULL, error_list =)`.
#' @param r_filter Parsed filter state (`parsed`, `raw`), as returned by `r_filter_from_json_filter()`.
#' @export
get_filter_info_sep <- (function(dataset_list, r_filter, filter_key_var) {
  error_list <- new_error_list()
  fi <- NULL

  if (identical(as.character(r_filter), NA_character_)) {
    error_list$push(FC$ERRORS$FILTER_IS_NA)
  } else if (isTRUE(is.na(r_filter[["parsed"]]))) {
    fi <- NULL
  } else {
    unfiltered_dataset_list_name <- attr(dataset_list, "dataset_list_name")
    filter_dataset_list_name <- r_filter[["parsed"]][["dataset_list_name"]]

    if (unfiltered_dataset_list_name != filter_dataset_list_name) {
      error_list$push(FC$ERRORS$UNFILTERED_DATASET_LIST_NAME_FILTER_DATASET_LIST_NAME_MISMATCH)
    } else {
      safe_filters <- r_filter[["parsed"]][["filters"]]
      fi <- tryCatch(
        {
          dataset_filter_info <- create_dataset_filter_info(dataset_list, safe_filters[["datasets_filter"]])
          subject_filter_info <- create_subject_filter_info(
            dataset_list,
            safe_filters[["subject_filter"]],
            filter_key_var
          )

          list(
            subject = subject_filter_info,
            dataset = dataset_filter_info
          )
        },
        error = function(e) {
          error <- FC$ERRORS$GENERIC_FILTER_APPLICATION
          error$message <- paste("Filter not applied. Error found:\n", e[["message"]])
          error_list$push(error)
          NA
        }
      )
    }
  }

  res <- list(
    result = fi,
    error_list = error_list
  )

  return(res)
}) |>
  shiny::maskReactiveContext()

json_validator <- function(...) jsonvalidate::json_validator(...)

# Lazy loading the filter validator is costly it also enables it to run in installed packages
from_filter_validator <- local({
  validator <- NULL
  function() {
    if (is.null(validator)) {
      validator <<- json_validator(
        system.file("from_filter_schema.json", package = "dv.manager", mustWork = TRUE),
        engine = "ajv",
        strict = TRUE
      )
    }
    validator
  }
})

from_filter_validate <- function(json) from_filter_validator()(json)

add_blockly_dependency <- function() {
  htmltools::htmlDependency(
    name = "filter_blockly",
    version = utils::packageVersion("dv.manager"),
    src = app_sys("filter/"),
    script = c("dv_filter_minified.js")
  )
}

new_filter_ui <- function(id, subject_dataset_name) {
  ns <- shiny::NS(id)

  init_tag <- shiny::tags[["script"]](
    shiny::HTML(
      sprintf(
        "dv_filter.init('%s', '%s', '%s', '%s', '%s', '%s', '%s')",
        escape_js_string(id),
        escape_js_string(subject_dataset_name),
        escape_js_string(ns(ID$FILTER_STATE_JSON_INPUT)),
        escape_js_string(ns(ID$SAVED_FILTER_STATE_JSON_MSG_INPUT)),
        escape_js_string(ns(ID$FILTER_MODE_INPUT)),
        escape_js_string(ns(ID$EXPORT_FILTER_CODE_INPUT)),
        escape_js_string(ns(ID$FILTER_LOG_INPUT))
      )
    )
  )

  tag_dv_filter_wrapper <- function(...) {
    shiny::tag("dv-filter-wrapper", list(...))
  }

  tag_dv_filter_dependencies <- function(...) {
    shiny::tag("dv-filter-dependencies", list(...))
  }

  tag_dv_filter_root <- function(...) {
    shiny::tag("dv-filter-root", list(...))
  }

  dependencies <- shiny::singleton(
    tag_dv_filter_dependencies(
      shiny::span(
        style = "display:none;",
        add_blockly_dependency(),
        # When attaching the dependencies on my own an error occurs when using multiple
        # When including an input perse the error disappears, this should be explored
        shiny::sliderInput(ns("IGNORE_INPUT_REQUIRED_FOR_DEPENDENCIES1"), label = NULL, min = 0, max = 0, value = 0),
        shiny::dateRangeInput(
          ns("IGNORE_INPUT_REQUIRED_FOR_DEPENDENCIES2"),
          label = NULL,
          start = "2001-01-01",
          end = "2001-01-01"
        ),
        shinyWidgets::pickerInput(ns("IGNORE_INPUT_REQUIRED_FOR_DEPENDENCIES3"), choices = c("A", "B"), multiple = TRUE)
      )
    )
  )

  combined_ui <- local({
    tag_dv_filter_wrapper(
      dependencies,
      tag_dv_filter_root(
        id = id,
        init_tag
      )
    )
  })

  combined_ui
}

#' @describeIn odg_exported_functions Filter information of `dataset_list` for the filter `json_filter` holds, as the
#'   app computes it. Returns the result of `merge_filter_info()`.
#' @export
filter_info_from_json <- function(dataset_list, json_filter, filter_key_var) {
  r_filter <- r_filter_from_json_filter(json_filter, "main_server")
  r_filter_info_sep <- get_filter_info_sep(
    dataset_list,
    r_filter,
    filter_key_var
  )
  merge_filter_info(r_filter_info_sep)
}

#' Check compatibility of a filter state with current `dataset_list`
#'
#' @param json_filter JSON filter state
#' @param dataset_list `[list]` Dataset list with a `dataset_list_name` attribute
#' @param filter_key_var key var for filtering
#' @return A character vector with the problems found, empty if the state is correct.
#' @details dataset_list name inside the filter is irrelevant
#' @keywords internal
#' @noRd
check_filter_state <- function(json_filter, dataset_list, filter_key_var) {
  # Before parsing, `jsonlite::fromJSON()` reads a string that is not JSON as a file path or URL
  if (!checkmate::test_string(json_filter) || !isTRUE(jsonlite::validate(json_filter))) {
    return("It is not valid JSON.")
  }

  r_filter <- r_filter_from_json_filter(json_filter, "check_filter_state")
  if (isTRUE(is.na(r_filter[["parsed"]]))) {
    return(character(0))
  }

  # nolint start
  # if (!isTRUE(from_filter_validate(json_filter))) {
  #   return("It is not a filter state.")
  # }
  # nolint end
  # get_filter_info_sep() rejects most non-schema compliant states.
  # Some  json will pass but they should be harmless (app starts and nothing is broken).
  # They should be hand-modified, the app does not produce them:
  # - extra fields
  # - a non-string `dataset_list_name`
  # - `null` in `values`
  # - `children` as an object ("cannot be represented"),
  # - `values` as a string or numbers insted of arrays (selects nothing).
  #
  # The only thing passing that would break the app is A non-list element (something that is not an object {...})
  # would error before the function's `tryCatch()`.
  # That can be covered by the check below.

  if (!is.list(r_filter[["parsed"]])) {
    return("It is not a filter state.")
  }

  dataset_list_name <- attr(dataset_list, "dataset_list_name")
  if (is.null(dataset_list_name)) {
    return("The app has no data to filter.")
  }

  r_filter[["parsed"]][["dataset_list_name"]] <- dataset_list_name
  get_filter_info_sep(dataset_list, r_filter, filter_key_var)[["error_list"]]$get_messages()
}

#' Check saved states
#'
#' @param saved_states list with the label of the filters as names and the JSON as value
#' @inheritParams check_filter_state
#' @return `[list]` `saved_states`: all of them, `[list]` named by their saved name, and `problems`: the problems of
#'   those that have any, `[list]` of `[character(1)]` named by their saved name.
#' @keywords internal
#' @noRd
check_saved_filter_states <- function(saved_states, dataset_list, filter_key_var) {
  saved_states <- saved_states %||% stats::setNames(list(), character(0))
  assert(
    checkmate::test_list(saved_states, names = "unique") &&
      all(vapply(saved_states, checkmate::test_string, logical(1))),
    "Saved filter states must be filter state JSON strings named by their saved name"
  )

  problems <- stats::setNames(list(), character(0))
  for (name in names(saved_states)) {
    state_problems <- check_filter_state(saved_states[[name]], dataset_list, filter_key_var)
    if (length(state_problems) > 0) {
      problems[[name]] <- paste(state_problems, collapse = " ")
    }
  }

  list(saved_states = saved_states, problems = problems)
}

#' Filter server
#'
#' @param id `[character(1)]` Module id.
#' @param dataset_list `[list]` Dataset list with a `dataset_list_name` attribute.
#' @param filter_key_var `[character(1)]` Subject ID variable.
#' @param skip_dataset_filters `[logical(1)]` Leave out the dataset filters, only the subject filter is shown.
#' @param state `[character(1) | NULL]` Default filter state JSON, used when the bookmark has none or it does not apply.
#' @param saved_states `[list | NULL]` Saved filter state JSONs named by their saved name, used when the bookmark has
#'   none. No caller passes it yet.
#' @return `[reactive]` Filter state JSON as the filter UI sends it.
#' @keywords internal
#' @noRd
new_filter_server <- function(
  id,
  dataset_list,
  filter_key_var,
  skip_dataset_filters = FALSE,
  state = NULL,
  saved_states = NULL
) {
  # JSONify null
  state <- state %||% "null"
  check_parsable_json_input(state)

  mod <- function(input, output, session) {
    shiny::setBookmarkExclude(
      c(
        "IGNORE_INPUT_REQUIRED_FOR_DEPENDENCIES1",
        "IGNORE_INPUT_REQUIRED_FOR_DEPENDENCIES2",
        "IGNORE_INPUT_REQUIRED_FOR_DEPENDENCIES3"
      )
    )
    ns <- session[["ns"]]
    ns_id <- ns(character(0))

    # Initialize filter
    local({
      # An app without dataset lists has nothing to filter, the filter UI is not initialized
      if (length(dataset_list) == 0) {
        return()
      }

      log_inform(paste("Listening to:", ns(ID$FILTER_STATE_JSON_INPUT)))
      log_inform(paste("Listening to:", ns(ID$SAVED_FILTER_STATE_JSON_MSG_INPUT)))

      ..t$add_period(session$ns("observeEvent send filter data"), TRUE)
      on.exit(..t$add_period(session$ns("observeEvent send filter data"), FALSE), add = TRUE)

      # Not convinced as it is removed somewhere else (app_server) (gvbu)
      session[["sendCustomMessage"]]("dv_manager_show_overlay", list(message = "Setting up filter"))

      # `shiny::testServer()` sessions have no restore context
      bmk_input <- if (is.null(session$restoreContext)) list() else session$restoreContext$asList()[["input"]]

      # Bookmarks may not correspond to currently loaded dataset
      problems <- character(0)

      # A filter being applicable only depends on the presence of the columns and their type. We can speed up this checkers
      # by removing all rows so the check below does not create masks, or create them trivially fast.
      dataset_list_no_rows <- lapply(dataset_list, function(dataset) dataset[0, , drop = FALSE])
      attributes(dataset_list_no_rows) <- attributes(dataset_list)

      # The first correct one of the bookmarked state and the default state, else no filter
      initial_filter <- "null"
      candidate_states <- list(bookmarked = bmk_input[[ns(ID$FILTER_STATE_JSON_INPUT)]], default = state)
      for (kind in names(candidate_states)[!vapply(candidate_states, is.null, logical(1))]) {
        state_problems <- check_filter_state(candidate_states[[kind]], dataset_list_no_rows, filter_key_var)
        if (length(state_problems) == 0) {
          initial_filter <- candidate_states[[kind]]
          break
        }
        state_problems <- paste(state_problems, collapse = " ")
        problems <- c(problems, sprintf("The %s filter was not loaded. %s", kind, state_problems))
      }

      checked_saved_states <- check_saved_filter_states(
        bmk_input[[ns(ID$SAVED_FILTER_STATE_JSON_MSG_INPUT)]] %||% saved_states,
        dataset_list_no_rows,
        filter_key_var
      )
      saved_states_bookmark <- checked_saved_states[["saved_states"]]
      saved_state_problems <- checked_saved_states[["problems"]]
      if (length(saved_state_problems) > 0) {
        log_inform(paste0(
          sprintf("[%s] Saved filters with problems: ", ns_id),
          paste(sprintf("`%s`", names(saved_state_problems)), collapse = ", ")
        ))
      }

      if (length(problems) > 0) {
        problems <- sprintf("[%s] %s", ns_id, problems)
        log_warn(paste(problems, collapse = "\n"))
        shiny::showNotification(shiny::div(lapply(problems, shiny::p)), type = "warning", duration = NULL)
      }

      filter_mode <- bmk_input[[ns(ID$FILTER_MODE_INPUT)]] %||% "Basic"

      log_inform(paste("Loading state", initial_filter))
      log_inform(paste("Loading saved states:", paste(names(saved_states_bookmark), collapse = ", ")))

      log_inform(paste0("Preparing init message for: ", ns_id))
      dataset_list_name <- attr(dataset_list, "dataset_list_name")
      current_dataset_lists <- stats::setNames(list(dataset_list), dataset_list_name)

      msg <- list(
        id = ns_id,
        dataset_list_name = attr(dataset_list, "dataset_list_name"),
        dataset_lists_filter_data = serialize_filter_data_to_client_bin64(current_dataset_lists),
        skip_dataset_filters = skip_dataset_filters,
        state = initial_filter,
        saved_states = saved_states_bookmark,
        saved_state_problems = saved_state_problems,
        filter_mode = filter_mode
      )

      log_inform(paste0("Sending init message for: ", ns_id))
      session[["sendCustomMessage"]](
        "init_filter_data_and_state",
        msg
      )
    })

    # The rows each dataset keeps are sent by `observe_filter_row_count()`, the filter information is computed outside

    output[[ID$EXPORT_FILTER_CODE_INPUT]] <- shiny::downloadHandler(
      filename = "filter.txt",
      content = function(file) {
        if (!checkmate::test_string(input[[ID$FILTER_STATE_JSON_INPUT]])) {
          data <- "null"
          shiny::showNotification("Empty filter exported. Please apply filter before exporting.", type = "warn")
        } else {
          data <- jsonlite::prettify(input[[ID$FILTER_STATE_JSON_INPUT]])
        }
        writeLines(
          data,
          con = file
        )
      },
      contentType = "application/json"
    )
    shiny::outputOptions(output, ID$EXPORT_FILTER_CODE_INPUT, suspendWhenHidden = FALSE)

    res <- shiny::reactive({
      input[[ID$FILTER_STATE_JSON_INPUT]]
    })

    return(res)
  }
  shiny::moduleServer(id, mod)
}

#' Send the rows each dataset keeps to the filter UI of `new_filter_server(id, ...)`
#'
#' @param id `[character(1)]` Id of the `new_filter_server()`.
#' @param filter_info `[shiny::reactive]` `result$filter_info` of `filter_info_from_json()` for the state that filter
#'   sends.
#' @keywords internal
#' @noRd
observe_filter_row_count <- function(id, filter_info) {
  mod <- function(input, output, session) {
    # The same namespace as the filter module with this id
    ns_id <- session[["ns"]](character(0))

    shiny::observeEvent(filter_info(), {
      r_filter_info <- filter_info()
      r_filter_info_names <- names(r_filter_info)

      row_count <- vector("list", length = length(r_filter_info))

      for (idx in seq_along(r_filter_info)) {
        row_count[[idx]] <- list(
          count = as_scalar(sum(r_filter_info[[idx]][["mask"]])),
          name = as_scalar(r_filter_info_names[[idx]])
        )
      }

      payload <- list(
        row_count = row_count
      )

      session[["sendCustomMessage"]](
        "update_filter_result",
        list(
          id = ns_id,
          json = toJSON(payload)
        )
      )
    })
  }
  shiny::moduleServer(id, mod)
}

#' @describeIn odg_exported_functions Parse the filter state sent by the filter UI. Returns `list(parsed =, raw =)`,
#'   or `NA_character_` if `json_filter` is not a non-empty string.
#' @param json_filter Filter state as a JSON string, or `NULL` before the filter sends one.
#' @param id Label for the log.
#' @param strict Validate `json_filter` against the filter schema before parsing.
#' @export
r_filter_from_json_filter <- function(json_filter, id = NA, strict = FALSE) {
  log_inform(paste("Processing filter", id))

  if (checkmate::test_string(json_filter, min.chars = 1)) {
    if (strict) {
      assert(from_filter_validate(json_filter), "failed to validate message from filter")
    }
    parsed_json <- deserialize_filter_state_from_client(json_filter)
    log_inform("Received regular JSON filter")
    res <- list(
      parsed = parsed_json %||% NA_character_,
      raw = json_filter
    )
  } else {
    log_inform("Received NA JSON filter")
    res <- NA_character_
  }
  res
}

binary_serialize_filter_data <- function(x) {
  C <- list(
    MAGICNUM = "FILTDATA",
    VERSION = 1L,
    ENDIANNESS = "little"
  )

  con <- rawConnection(raw(0), open = "wb")
  on.exit(close(con))

  w <- function(x) {
    writeBin(x, con = con, endian = C$ENDIANNESS)
  }

  w_int <- function(x) {
    x <- as.integer(x)
    writeBin(x, con = con, endian = C$ENDIANNESS)
  }

  w_double <- function(x) {
    x <- as.double(x)
    writeBin(x, con = con, endian = C$ENDIANNESS)
  }

  w_doubles <- function(x) {
    x <- as.double(x)
    writeBin(x, con = con, endian = C$ENDIANNESS)
  }

  w_string <- function(x) {
    string_len <- nchar(x) # length of rawToChar
    w_int(string_len + 1)
    writeBin(x, con = con, endian = C$ENDIANNESS)
  }

  w_strings <- function(x) {
    for (s in x) {
      w_string(s)
    }
  }

  w(C$MAGICNUM)
  w_int(C$VERSION)

  FDF <- FC$FDF
  K <- FC$KIND

  dataset_lists <- x[[FDF$DATASET_LISTS]]
  dataset_lists_len <- length(dataset_lists)
  w_int(dataset_lists_len)

  for (dataset_list_idx in seq_len(dataset_lists_len)) {
    dataset_list_name <- dataset_lists[[dataset_list_idx]][[FDF$NAME]]
    dataset_list <- dataset_lists[[dataset_list_idx]][[FDF$DATASET_LIST]]
    dataset_list_len <- length(dataset_list)
    w_string(dataset_list_name)
    w_int(dataset_list_len)

    for (dataset_idx in seq_len(dataset_list_len)) {
      dataset_name <- dataset_list[[dataset_idx]][[FDF$NAME]]
      dataset_label <- dataset_list[[dataset_idx]][[FDF$LABEL]]
      dataset_var <- dataset_list[[dataset_idx]][[FDF$VARIABLES]]
      dataset_nrow <- dataset_list[[dataset_idx]][[FDF$NROW]]
      dataset_nvar <- length(dataset_var)
      w_string(dataset_name)
      w_string(dataset_label)
      w_int(dataset_nrow)
      w_int(dataset_nvar)

      for (var_idx in seq_len(dataset_nvar)) {
        var <- dataset_var[[var_idx]]
        kind <- var[[FDF$KIND]]
        w_string(var[[FDF$NAME]])
        w_string(var[[FDF$LABEL]])
        w_string(var[[FDF$CLASS]])
        w_string(kind)
        w_int(var[[FDF$NA_COUNT]])

        if (kind == K$CATEGORICAL) {
          var_value <- var[[FDF$VALUE]]
          var_count <- var[[FDF$COUNT]]
          w_int(length(var_value))
          w_strings(var_value)
          w_int(var_count)
        } else if (kind == K$NUMERICAL) {
          w_double(var[[FDF$MIN]])
          w_double(var[[FDF$MAX]])
          w_int(length(var[[FDF$DENSITY]]))
          w_doubles(var[[FDF$DENSITY]])
        } else if (kind == K$DATE) {
          w_double(var[[FDF$MIN]])
          w_double(var[[FDF$MAX]])
        } else {
          log_warn(paste("Unknown kind", kind))
        }
      }
    }
  }

  buf <- rawConnectionValue(con)

  return(buf)
}

#' @noRd
#' @useDynLib dv.manager
#' @keywords internal
binary_deserialize_filter_data_C <- function(x) {
  .Call("binary_deserialize_filter_data_C", x, PACKAGE = "dv.manager")
}

#' @noRd
#' @useDynLib dv.manager
#' @keywords internal
binary_serialize_filter_data_C <- function(x) {
  ..t$add_period("binary_serialize_filter_data_C", TRUE)
  on.exit(..t$add_period("binary_serialize_filter_data_C", FALSE), add = TRUE)
  .Call("binary_serialize_filter_data_C", x, PACKAGE = "dv.manager")
}

binary_deserialize_filter_data <- function(x) {
  C <- pack_of_constants(
    MAGICNUM = "FILTDATA",
    VERSION = 1L,
    ENDIANNESS = "little"
  )

  FDF <- FC$FDF
  K <- FC$KIND

  con <- rawConnection(x, open = "rb")
  on.exit(close(con))

  r_int <- function() {
    x <- readBin(con = con, what = integer(0), n = 1L, endian = C$ENDIANNESS)
    x
  }

  r_double <- function() {
    x <- readBin(con = con, what = double(0), n = 1L, endian = C$ENDIANNESS)
    x
  }

  r_doubles <- function() {
    doubles_length <- r_int()
    x <- readBin(con = con, what = double(0), n = doubles_length, endian = C$ENDIANNESS)
    x
  }

  r_ints_n <- function(n) {
    x <- readBin(con = con, what = integer(0), n = n, endian = C$ENDIANNESS)
    x
  }

  r_string <- function() {
    r_int() # readBin uses the NULL character at the end of the string
    x <- readBin(con = con, what = character(), n = 1, size = 1, endian = C$ENDIANNESS)
    x
  }

  magic <- readBin(con = con, what = character(0), n = 1, endian = C$ENDIANNESS)
  stopifnot(identical(magic, C$MAGICNUM))

  version <- r_int()
  stopifnot(identical(version, C$VERSION))

  dataset_lists <- list()
  dataset_lists_len <- r_int()

  for (dataset_list_idx in seq_len(dataset_lists_len)) {
    dataset_list <- list()
    dataset_list_name <- r_string()
    dataset_list_len <- r_int()

    for (dataset_idx in seq_len(dataset_list_len)) {
      dataset <- list()
      dataset[[FDF$NAME]] <- r_string()
      dataset[[FDF$LABEL]] <- r_string()
      dataset[[FDF$NROW]] <- r_int()
      dataset_nvar <- r_int()
      dataset_var <- list()

      for (var_idx in seq_len(dataset_nvar)) {
        var <- list()
        var[[FDF$NAME]] <- r_string()
        var[[FDF$LABEL]] <- r_string()
        var[[FDF$CLASS]] <- r_string()
        kind <- r_string()
        var[[FDF$KIND]] <- kind
        var[[FDF$NA_COUNT]] <- r_int()

        if (kind == K$CATEGORICAL) {
          value_len <- r_int()
          var[[FDF$VALUE]] <- vector(mode = "character", length = value_len)
          for (idx in seq_len(value_len)) {
            var[[FDF$VALUE]][[idx]] <- r_string()
          }
          var[[FDF$COUNT]] <- r_ints_n(value_len)
        } else if (kind == K$NUMERICAL) {
          var[[FDF$MIN]] <- r_double()
          var[[FDF$MAX]] <- r_double()
          var[[FDF$DENSITY]] <- r_doubles()
        } else if (kind == K$DATE) {
          var[[FDF$MIN]] <- r_double()
          var[[FDF$MAX]] <- r_double()
        } else {
          log_warn(paste("Unknown kind", kind))
        }
        dataset_var[[var_idx]] <- var
      }
      dataset[[FDF$VARIABLES]] <- dataset_var
      dataset_list[[dataset_idx]] <- dataset
    }
    dataset_lists[[dataset_list_idx]] <- list(dataset_list_name, dataset_list)
  }

  x <- list(dataset_lists)

  return(x)
}

#' @noRd
#' @useDynLib dv.manager
#' @keywords internal
has_finite_C <- function(x) {
  .Call("has_finite_C", x, PACKAGE = "dv.manager")
}

#' @noRd
#' @useDynLib dv.manager
#' @keywords internal
count_factor_C <- function(x) {
  .Call("count_factor_C", x, PACKAGE = "dv.manager")
}
#' @noRd
#' @useDynLib dv.manager
#' @keywords internal
max_min_count_na_C <- function(x) {
  .Call("max_min_count_na_C", x, PACKAGE = "dv.manager")
}

get_filtered_dataset_ <- function(
  unfiltered_dataset_list,
  filter_info,
  name,
  vars,
  mask
) {
  checkmate::assert_subset(x = name, names(unfiltered_dataset_list))

  if (missing(vars)) {
    vars <- colnames(unfiltered_dataset_list[[name]])
  }

  if (missing(mask)) {
    mask <- TRUE
  }

  checkmate::assert_subset(x = vars, names(unfiltered_dataset_list[[name]]))

  ufd <- unfiltered_dataset_list[[name]]
  ds_lbl <- attr(ufd, "label")
  ds_lvl <- filter_info[[name]][["lvls"]]
  ds_mask <- filter_info[[name]][["mask"]] & mask

  # Depending on the type of subsetting unrequired extra copies can be made because:
  # (Allocation is always done because we are assigning but are only concerned about the `data` itself not the `pointer` to the data)
  # We have to be careful with row indexing that always triggers copy behavior
  # nolint start
  # ds <- data.frame(a = 1:2, b = 3:4, c = 5:6)
  # full_copy <- ds[c(TRUE, TRUE), c("a", "b", "c"), drop = FALSE] # <--- DANGEROUS, copy but all  is the same
  # no_copy <- ds[, c("a", "c"), drop = FALSE] # Takes columns as is but the address is the same
  # required_copy <- ds[c(TRUE, FALSE), c("a", "c"), drop = FALSE] # Copy of all columns is required as the number of rows varies
  # lobstr::ref(ds, full_copy, no_copy, required_copy)
  # nolint end

  if (all(ds_mask)) {
    fd <- ufd[, vars, drop = FALSE]
  } else {
    # nolint start
    # Fastest option:
    # microbenchmark::microbenchmark(iris[mask, cols, drop = FALSE], iris[mask,,drop = FALSE][cols], iris[cols][mask,,drop = FALSE], times = 1e4)
    # nolint end
    fd <- unfiltered_dataset_list[[name]][ds_mask, vars, drop = FALSE]
  }

  # Even when the mask is all TRUE, levels may change e.g.: dropping a level that is not present in any rows
  # As modifying the level may imply label lost, label copy is also required
  # Both functions below do only create copies when, levels or labels change.

  fd <- apply_lvls_info_to_ds(ufd, fd, ds_lvl)
  fd <- copy_labels_from_dataset(ufd, fd)

  if (!is.null(ds_lbl)) {
    attr(fd, "label") <- ds_lbl
  }
  fd
}

#' @describeIn odg_exported_functions Apply the resolved filter info to a single dataset. Returns the filtered
#'   data.frame, with levels and labels carried over from the unfiltered dataset.
#' @param name Name of the dataset to filter.
#' @param vars Columns to keep. Omit (do not pass `NULL`) to keep all of them.
#' @param mask Logical vector ANDed with the filter mask. Omit (do not pass `NULL`) to apply the filter mask alone.
#' @param filter_info `odg_unfiltered_dataset_list_with_filter_info()` takes the result of `filter_info_from_json()`;
#'   `get_filtered_dataset()`, `get_filtered_dataset_list()` and `txt_tree_from_filter_info()` its `result$filter_info`.
#' @export
get_filtered_dataset <- function(dataset_list, filter_info, name, vars, mask) {
  get_filtered_dataset_(
    as_safe_list(dataset_list),
    as_safe_list(filter_info),
    name,
    vars,
    mask
  )
}


#' @describeIn odg_exported_functions Apply the resolved filter info to every dataset in the list. Returns a named
#'   list of filtered data.frames, one per entry of `dataset_list`.
#' @export
get_filtered_dataset_list <- function(dataset_list, filter_info) {
  ufd <- dataset_list
  res <- vector(mode = "list", length = length(ufd))
  names(res) <- names(ufd)

  for (nm in names(res)) {
    res[[nm]] <- get_filtered_dataset(dataset_list, filter_info, nm)
  }

  res
}

apply_lvls_info_to_ds <- function(unfiltered_dataset, filtered_dataset, ds_lvl) {
  ds_names <- names(filtered_dataset)
  ds_lvl_names <- names(ds_lvl)
  candidate_vars <- intersect(ds_names, ds_lvl_names)
  for (var_idx in seq_along(candidate_vars)) {
    var_name <- candidate_vars[[var_idx]]

    unfiltered_var <- unfiltered_dataset[[var_name]]
    all_possible_lvls <- levels(unfiltered_var)

    filtered_var <- filtered_dataset[[var_name]]
    present_lvls <- levels(droplevels(filtered_var))

    # Applying lvls have the following side case
    # - A factor level may be filtered out using a filter, therefore the lvl should be dropped
    # BUT another filter with an operation, or, may reintroduce a row with a lvl that is supposed to be dropped
    # Therefore we force all levels present in the variable to not be dropped
    new_lvls <- union(present_lvls, ds_lvl[[var_name]])

    # If new levels are equal to unfiltered levels, we do not create a new factor
    if (!identical(all_possible_lvls, new_lvls)) {
      new_lvls <- match_set_order(all_possible_lvls, new_lvls)
      filtered_dataset[[var_name]] <- factor(filtered_dataset[[var_name]], new_lvls)
    }
  }
  filtered_dataset
}


# TODO: Add HTML spans with tooltip info
# TODO: Add the state at each of the levels, it should be possible when we calculate the masks and the levels in the dataset

#' @describeIn odg_exported_functions Describe the filter `json_filter` holds, applied to `dataset_list` with
#'   `filter_info` (`result$filter_info` of `filter_info_from_json()`), as a plain-text tree for the output document.
#'   Returns `list(txt =, references =)`: the tree as a single string, and the values of subsets too long to print
#'   inline, numbered by the `See filter reference (n)` markers left in `txt`. Range bounds print with 15 significant
#'   digits; a bound that needs more is marked `(rounded)`, while the filter applies its exact value.
#' @export
txt_tree_from_filter_info <- function(dataset_list, filter_info, json_filter) {
  TC <- c(
    h = "\u2500", # ─
    v = "\u2502 ", # │(spc)
    vr = "\u251C\u2500", # ├─
    ur = "\u2514\u2500", # └─
    spc = "  " # double space
  )
  MAX_PRINTED_SUBSET_VALUES <- 5

  f <- r_filter_from_json_filter(json_filter, "main_server")[["parsed"]][["filters"]]
  udl <- dataset_list

  reference_list <- list()

  actions <- local({
    comb_txt_tree <- function(el) {
      curr_txt_tree <- character(0)
      curr_txt_tree[[1]] <- paste0(" ", el[[FC$FE$F$OPERATION]])
      children <- el[[FC$FE$F$CHILDREN]]
      children_length <- length(children)

      for (idx in seq_along(children)) {
        child <- children[[idx]]
        if (idx == children_length) {
          tree_char <- TC[["ur"]]
          tree_prefix <- TC[["spc"]]
        } else {
          tree_char <- TC[["vr"]]
          tree_prefix <- TC[["v"]]
        }

        operation <- child[[FC$FE$F$OPERATION]]
        child_txt_tree <- actions[[operation]](child)
        child_txt_tree[[1]] <- paste0(" ", tree_char, child_txt_tree[[1]])
        idx_from_second <- seq_along(child_txt_tree)[-1] # secure verrsion of 2:length(x)
        child_txt_tree[idx_from_second] <- paste0(" ", tree_prefix, child_txt_tree[idx_from_second])
        curr_txt_tree <- c(curr_txt_tree, child_txt_tree)
      }
      curr_txt_tree
    }

    actions <- list()
    actions[c(
      FC$FE$COMB$AND,
      FC$FE$COMB$OR,
      FC$FE$COMB$NOT,
      FC$SFE$COMB$UNION,
      FC$SFE$COMB$INTERSECT,
      FC$SFE$COMB$COMPLEMENT
    )] <- list(comb_txt_tree)

    actions[[FC$FE$OP$SUBSET]] <- function(el) {
      ctt <- character(0)
      var_name <- el[[FC$FE$F$VARIABLE]]
      dataset_name <- el[[FC$FE$F$DATASET]]
      var_label <- get_lbl_robust(udl[[dataset_name]], var_name)
      dataset_label <- get_lbl_robust(udl, dataset_name)
      values <- el[[FC$FE$F$VALUES]]
      values_length <- length(values)

      ctt[[length(ctt) + 1]] <- paste0(" ", "Variable: ", var_label, " [", var_name, "]")
      ctt[[length(ctt) + 1]] <- paste0(" ", TC[["vr"]], " Dataset: ", dataset_label, " [", dataset_name, "]")
      ctt[[length(ctt) + 1]] <- paste0(" ", TC[["vr"]], " Selected ", values_length, " value(s)")

      printed_values <- local({
        if (values_length > MAX_PRINTED_SUBSET_VALUES) {
          nxt_reference_idx <- length(reference_list) + 1
          reference_list[[nxt_reference_idx]] <<- values
          c(
            values[1:MAX_PRINTED_SUBSET_VALUES],
            paste0(
              "... (",
              values_length - MAX_PRINTED_SUBSET_VALUES,
              " values not shown. See filter reference (",
              nxt_reference_idx,
              "))"
            )
          )
        } else {
          values
        }
      })

      printed_values_length <- length(printed_values)
      vu <- character(printed_values_length)
      for (idx in seq_along(printed_values)) {
        if (idx == printed_values_length) {
          tree_char <- TC[["ur"]]
          tree_prefix <- TC[["spc"]]
        } else {
          tree_char <- TC[["vr"]]
          tree_prefix <- TC[["v"]]
        }

        vu[[idx]] <- paste0(" ", TC[["v"]], " ", tree_char, " ", printed_values[idx])
      }
      ctt <- c(ctt, vu)
      ctt[[length(ctt) + 1]] <- paste0(" ", TC[["ur"]], " Include NA: ", el[[FC$FE$F$INCLUDE_NA]])
      ctt[[length(ctt) + 1]] <- ""
      ctt
    }
    # Numbers print with 15 significant digits, so a bound needing more (e.g. 59.999999999999993 prints as 60) is
    # marked: the filter applies its exact value
    # TODO: Check if it is possible to replace the rounded warning by an heuristic than prints the correct precision
    format_bound <- function(x) {
      txt <- as.character(x)
      is_rounded <- is.numeric(x) && length(x) == 1 && !is.na(x) && as.numeric(txt) != x
      if (is_rounded) paste(txt, ODG$MSG$ROUNDED_BOUND) else txt
    }
    actions[[FC$FE$OP$RANGE]] <- function(el) {
      ctt <- character(0)
      var_name <- el[[FC$FE$F$VARIABLE]]
      dataset_name <- el[[FC$FE$F$DATASET]]
      var_label <- get_lbl_robust(udl[[dataset_name]], var_name)
      dataset_label <- get_lbl_robust(udl, dataset_name)
      ctt[[length(ctt) + 1]] <- paste0(" ", "Variable: ", var_label, " [", var_name, "]")
      ctt[[length(ctt) + 1]] <- paste0(" ", TC[["vr"]], " Dataset: ", dataset_label, " [", dataset_name, "]")
      ctt[[length(ctt) + 1]] <- paste0(" ", TC[["vr"]], " Min: ", format_bound(el[[FC$FE$F$MIN]]))
      ctt[[length(ctt) + 1]] <- paste0(" ", TC[["vr"]], " Max: ", format_bound(el[[FC$FE$F$MAX]]))
      ctt[[length(ctt) + 1]] <- paste0(" ", TC[["ur"]], " Include NA: ", el[[FC$FE$F$INCLUDE_NA]])
      ctt[[length(ctt) + 1]] <- ""
      ctt
    }
    actions[[FC$FE$OP$DATE]] <- actions[[FC$FE$OP$RANGE]]
    actions
  })

  create_single_txt_tree <- function(el, root_el) {
    curr_txt_tree <- root_el
    children <- el[[FC$FE$F$CHILDREN]]
    last_child_idx <- length(children)

    for (idx in seq_along(children)) {
      child <- children[[idx]]
      if (idx == last_child_idx) {
        tree_char <- TC[["ur"]]
        tree_prefix <- TC[["spc"]]
      } else {
        tree_char <- TC[["vr"]]
        tree_prefix <- TC[["v"]]
      }
      operation <- child[[FC$FE$F$OPERATION]]
      child_txt_tree <- actions[[operation]](child)
      child_txt_tree[[1]] <- paste0(tree_char, child_txt_tree[[1]])
      idx_from_second <- seq_along(child_txt_tree)[-1] # secure verrsion of 2:length(x)
      child_txt_tree[idx_from_second] <- paste0(tree_prefix, child_txt_tree[idx_from_second])
      curr_txt_tree <- c(curr_txt_tree, child_txt_tree)
    }

    curr_txt_tree
  }

  filter_txt_tree <- paste0(
    create_single_txt_tree(f[["subject_filter"]], "Subject filter"),
    collapse = "\n"
  )
  ds_txt_tree <- local({
    finfo <- filter_info
    res <- character(0)
    for (nm in names(finfo)) {
      dataset_label <- dataset_label <- get_lbl_robust(udl, nm)
      dataset_label <- paste0(dataset_label, " [", nm, "]")
      kept_rows <- sum(finfo[[nm]][["mask"]])
      total_rows <- length(finfo[[nm]][["mask"]])
      dropped_rows <- total_rows - kept_rows
      res[[nm]] <- paste0(
        dataset_label,
        " (",
        kept_rows,
        " out of ",
        total_rows,
        " ",
        TC[["h"]],
        " ",
        dropped_rows,
        " rows dropped",
        ")"
      )
    }
    res
  })

  for (ds_filter in f[["datasets_filter"]][["children"]]) {
    nm <- ds_filter[[FC$FE$F$NAME]]
    ds_txt_tree[[nm]] <- paste0(
      create_single_txt_tree(ds_filter, ds_txt_tree[[nm]]),
      collapse = "\n"
    )
  }

  filter_txt_tree <- paste0(c(filter_txt_tree, ds_txt_tree), "\n", collapse = "\n")
  list(
    txt = filter_txt_tree,
    references = reference_list
  )
}
