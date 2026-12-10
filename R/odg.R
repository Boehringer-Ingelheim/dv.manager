#### PREFACE STARTS

# @order 1 First block read so it can group all the other docs required just because of ODG
#
# For convenience it also imports `opt_chunk` function from {knitr}. Otherwise the checker complains that the package
# is never used because it is only used inside the templates.
#
#' Functions exported for the output document generation (ODG)
#'
#' Internal, do not use. This document groups all functions in dv.manager that must be exported because of ODG. They are
#'  not meant to be called by apps or modules, and they can change without notice.
#'
#' @param dataset_list Named list of data.frames.
#' @param filter_key_var Column identifying subjects.
#' @name odg_exported_functions
#'
#' @importFrom knitr opts_chunk
#'
#' @keywords internal
#' @order 1
NULL

#### PREFACE ENDS

#' Render an ODG Rmd to a PDF in a zip file
#'
#' Runs in a fresh `callr::r()` subprocess (or can be called directly, e.g. in
#' tests) — everything needed must arrive as an argument, nothing carries over
#' from the caller's session.
#'
#' @param rmarkdown The full .Rmd document content, as a single string. Must render to a PDF.
#' @param header The `header.tex` content, as a single string.
#' @param pdf_attach_function `function(pdf, attachment)` used to attach the Rmd and the session info
#'   to the rendered PDF. Injected so it can be tested independently.
#' @param absolute_zip_path Absolute path the resulting zip file is written to. The zip is written from inside the
#'   temporary render directory, deleted on exit, where a relative path would resolve.
#' @param document_name Base name of the .Rmd and of its rendered output, as returned by `sanitize_odg_file_name()`.
#'   Must not be `header` in any case: a PDF render writes `<document_name>.tex`, which would overwrite `header.tex`.
#' @param quiet Silences both `rmarkdown::render()` and the zip step's output.
#' @return `absolute_zip_path`, with an `error_msg` attribute (character(0) on success,
#'   the error message on failure). Errors if `document_name` collides with `header.tex`, if no zip command is found
#'   or if zipping fails.
#' @keywords internal
#' @noRd
render_odg_document <- function(
  rmarkdown,
  header,
  pdf_attach_function,
  absolute_zip_path,
  document_name,
  quiet = TRUE
) {
  # TODO: check after the render if there was a discrepancy between the document data and app data. Return hash after document generation and check. The show an error/awrning in the app

  # Constants from ODG are not used here. This runs in an empty session so it should be as independent as possible
  # from the environment, otherwise when using devtools load_all things can get messy.
  header_file <- "header.tex"
  session_info_file <- "session_info.txt"
  error_file <- "error.txt"

  checkmate::assert_string(document_name, min.chars = 1)
  if (identical(tolower(paste0(document_name, ".tex")), tolower(header_file))) {
    stop(sprintf("`document_name` (%s) would overwrite %s when rendering a PDF", document_name, header_file))
  }
  rmd_file <- paste0(document_name, ".Rmd")

  odg_dir <- tempfile(pattern = "odg")
  if (!quiet) {
    message(sprintf("Generating output documentation in %s", odg_dir))
  }
  dir.create(odg_dir)

  old_wd <- getwd()
  on.exit(
    {
      setwd(old_wd) # Move out before unlink
      if (dir.exists(odg_dir)) {
        unlink(odg_dir, recursive = TRUE)
        if (!quiet) {
          message(sprintf("Removing dir %s", odg_dir))
        }
      }
    },
    add = TRUE
  )
  setwd(odg_dir)

  writeLines(rmarkdown, rmd_file)
  writeLines(header, header_file)

  error_msg <- character(0)
  tryCatch(
    {
      # `render()` evaluates in `parent.frame()` by default. This lets the rmd change values in parent.frame()
      # One chunk coud overwrite `absolute_zip_path`, `odg_dir`, `error_msg`, ... and change the behavior or cause an
      # error
      # Although we control we evaluate in a new environment.
      output_file <- rmarkdown::render(
        input = rmd_file,
        output_dir = odg_dir,
        quiet = quiet,
        envir = new.env(parent = globalenv())
      )
      writeLines(utils::capture.output(sessioninfo::session_info()), session_info_file)
      pdf_attach_function(output_file, rmd_file)
      pdf_attach_function(output_file, session_info_file)
      unlink(session_info_file)
    },
    error = function(e) {
      error_msg <<- e$message
      warning(sprintf("Error generating output documentation in %s\n%s", odg_dir, error_msg))
      writeLines(c("Error generating output documentation", error_msg), error_file)
    }
  )

  # This env variable is not always configured so some heuristics are included to find zip
  zip_command <- Sys.getenv("R_ZIPCMD")
  if (!nzchar(zip_command)) {
    zip_command <- unname(Sys.which("zip"))
  }
  if (!nzchar(zip_command)) {
    stop("zip command not found: set `R_ZIPCMD` or add zip to the PATH")
  }
  # `utils::zip()` returns the command's exit status, not the zip file
  zip_status <- utils::zip(
    absolute_zip_path,
    list.files(odg_dir),
    flags = if (quiet) "-r9Xq" else "-r9X",
    zip = zip_command
  )
  if (zip_status != 0) {
    stop("zip failed with status ", zip_status)
  }
  structure(absolute_zip_path, error_msg = error_msg)
}

#' Attach a file to a PDF in place
#'
#' @param pdf Path to an existing PDF, overwritten in place. Requires qpdf on PATH.
#' @param attachment Path to the file to embed, keyed by its basename.
#' @return `pdf`, invisibly.
#' @keywords internal
#' @noRd
pdf_attach <- function(pdf, attachment) {
  stopifnot(file.exists(pdf), file.exists(attachment))
  if (!nzchar(Sys.which("qpdf"))) {
    warning("qpdf command-line tool not found on PATH")
  } else {
    status <- system2("qpdf", shQuote(c(pdf, "--add-attachment", attachment, "--", "--replace-input")))
    if (status != 0) {
      stop("qpdf failed with status ", status)
    }
  }
  invisible(pdf)
}

# ODG below uses this function so it must be defined before ODG is called!
#' Fill `{{KEY}}` placeholders in one pass
#'
#' Inserted values are not rescanned, so a value holding a placeholder is kept verbatim. Placeholders not named in
#' `values` are left untouched.
#'
#' @param template `[character(1)]` Text with `{{KEY}}` placeholders.
#' @param values `[list]` `character(1)` replacements, named by `KEY`.
#' @return `[character(1)]` Filled template.
#' @keywords internal
#' @noRd
fill_template <- function(template, values) {
  pattern <- sprintf("\\{\\{(%s)\\}\\}", paste(names(values), collapse = "|"))
  matches <- gregexpr(pattern, template)
  regmatches(template, matches) <- lapply(regmatches(template, matches), function(placeholders) {
    keys <- substr(placeholders, 3, nchar(placeholders) - 2)
    vapply(values[keys], identity, character(1), USE.NAMES = FALSE)
  })
  template
}

ODG <- local({
  # See "Chunk labels" in vignette("odg")
  reserved_namespace <- "odg"
  odg_ns <- function(name) paste0(reserved_namespace, "-", name)
  # R names cannot hold the `-` of `odg_ns()`
  odg_var <- function(name) paste0(reserved_namespace, "_", name)

  ODG <- poc(
    ID = poc(
      ODG_CODE = "odg_code",
      ODG_CODE_MENU = "odg_code_menu",
      ODG_MENU_SELECTION = "odg_menu_selection",
      FILE_NAME = "odg_file_name"
    ),
    ATTR = "odg_element_type",
    ELEMENT_KIND = poc(
      ERROR = "error",
      CHUNK = "chunk"
    ),
    # The document is a PDF, modules give its chunk as `codegen[[ODG$OUTPUT_FORMAT$PDF]]`
    OUTPUT_FORMAT = poc(
      PDF = "pdf"
    ),
    MSG = poc(
      ODG_BUTTON = "Generate Output Documentation",
      OUTPUTS_CARD = "Outputs",
      FILE_NAME_CARD = "File name",
      NOTHING_TO_GENERATE = "No outputs available",
      RENDER_FAILED = paste(
        "The output documentation could not be rendered.",
        "The downloaded file includes the error details (error.txt)."
      ),
      GENERATION_FAILED = "The output documentation could not be generated. No file was downloaded.",
      ROUNDED_BOUND = "(rounded)"
    ),
    VAL = poc(
      # Currently only all ODG is possible it is kept as a dummy value for the button
      ODG_ALL = "all"
    ),
    HASH_ALGO = "xxhash64",
    # Variables the document defines, templates refer to them as `{{<NAME>_VAR}}`. Names ending in `_` are private,
    # defined inside a `local()` or used by dv.manager's own sections only. Modules get the others through the
    # `afmm[["odg"]][["id"]]` of `app_server_()`
    VARNAME = poc(
      FILTER_KEY = odg_var("filter_key"),
      DATASET_LIST_NAME_ = odg_var("dataset_list_name"),
      DATASET_LIST_FN_ = odg_var("dataset_list_fn"),
      DATASET_LIST = odg_var("dataset_list"),
      FILTER_JSON = odg_var("filter_json"),
      FILTER_INFO = odg_var("filter_info"),
      UNFILTERED_INFO_DATASET_LIST = odg_var("unfiltered_dataset_list_with_filter_info"),
      FILTERED_DATASET_LIST = odg_var("filtered_dataset_list"),
      FILTER_TXT_TREE_ = odg_var("filter_txt_tree")
    ),
    RESERVED_NAMESPACE = reserved_namespace,
    # Templates refer to them as `{{<NAME>}}`
    CHUNK_LABEL = poc(
      SETUP = odg_ns("setup"),
      CONDITION_CATCHER = odg_ns("condition_catcher"),
      DATA_SOURCE = odg_ns("data_source"),
      DYNAMIC_DATA_HASH = odg_ns("dynamic_data_hash"),
      DATA_MODIFICATION_DATES = odg_ns("data_modification_dates"),
      FILTER_TXT = odg_ns("filter_txt"),
      FILTER_REFERENCE_LIST = odg_ns("filter_reference_list"),
      SESSION_INFO = odg_ns("session_info"),
      WARNINGS_SUMMARY = odg_ns("warnings_summary")
    ),
    FILE_NAME = poc(
      DEFAULT = "odg",
      MAX_CHARS = 100L,
      RESERVED = "header"
    ),
    # Where to find the air formatter, checked before the PATH, see `format_odg_code()`
    AIR_PATH = poc(
      ENV_VAR = "DV_ODG_AIR_PATH",
      OPTION = "dv_odg_air_path"
    )
  )

  ODG[["TEMPLATES"]] <- list()

  ODG[["TEMPLATES"]][["HEADER"]] <- r"--(
---
title: "Output Documentation"
date: "`r format(Sys.Date(), '%B %d, %Y')`"
output:
  pdf_document:
    keep_tex: true
    toc: true
    toc_depth: 3
    number_sections: false
    df_print: kable
    latex_engine: xelatex    
    # fvextra: modules (e.g. dv.papo) emit breakable `Verbatim` blocks
    extra_dependencies: ["lscape", "fvextra"]
    # Fonts are set in header
    includes:
      in_header: header.tex
geometry: margin=2cm
papersize: a4
---

```{r {{SETUP}}, include=FALSE}
knitr::opts_chunk$set(
  echo = FALSE,
  tidy = TRUE,
  fig.width = 10,
  fig.height = 6,
  out.width = "90%",
  fig.align = "center", # one paragraph per plot, so several plots in a chunk stack instead of sharing a line
  dpi = 300,
  dev = "cairo_pdf"     # vector output, sharp text
)
    
```
  
```{r {{CONDITION_CATCHER}}, include=FALSE}
# storage for everything we capture
.condition_log <- data.frame(
  chunk   = character(0),
  type    = character(0),
  message = character(0),
  stringsAsFactors = FALSE
)

.log_condition <- function(type, x, options) {
  .condition_log <<- rbind(
    .condition_log,
    data.frame(
      chunk   = options$label,
      type    = type,
      message = trimws(x),
      stringsAsFactors = FALSE
    )
  )
  "" # suppress default inline printing of the warning/message
}

knitr::knit_hooks$set(
  warning = function(x, options) .log_condition("warning", x, options),
  message = function(x, options) .log_condition("message", x, options)
)
```

)--"

  ODG[["TEMPLATES"]][["SESSION_INFO"]] <- r"--(

```{r {{SESSION_INFO}}, results = 'asis'}
  session_lines <- utils::capture.output(sessioninfo::session_info())
  # Verbatim isn't measured by \beginwidepage, only longtables are; pass the width explicitly
  max_char_width <- max(nchar(session_lines, type = "width"), 0L)

  latex <- paste(
    c(
      "\\newpage",
      paste0("\\beginwidepage{", max_char_width, "}"),
      "\\begingroup",
      "\\wptabfont",
      "\\section{Session Info}",
      "\\begin{verbatim}",
      session_lines,
      "\\end{verbatim}",
      "\\endgroup",
      "\\stopwidepage"
    ),
    collapse = "\n"
  )
  cat("\n\n", latex, "\n\n", sep = "")
```

)--"

  ODG[["TEMPLATES"]][["FOOTER"]] <- r"--(
```{r {{WARNINGS_SUMMARY}}, echo=FALSE, results='asis'}
n <- nrow(.condition_log)
color <- if (n == 0) "black" else "red"

cat(sprintf("# Warnings \\& Messages \\texorpdfstring{\\textcolor{%s}{(%d)}}{(%d)}\n\n",color, n, n))

if (n == 0) {
  cat("No warnings or messages were produced during rendering.\n")
} else {
  # Raw LaTeX with escaped text, as markdown would read `*`, `_`, `$`, ... in the messages as markup
  items <- sprintf(
    "\\item \\textbf{[%s]} \\texttt{%s}: %s",
    toupper(.condition_log$type),
    dv.manager::odg_escape_latex(.condition_log$chunk),
    dv.manager::odg_escape_latex(.condition_log$message)
  )
  cat("```{=latex}", "\\begin{itemize}", items, "\\end{itemize}", "```", sep = "\n")
}
```
)--"

  # The templates are raw strings, so they refer to the chunk labels as `{{<NAME>}}` placeholders
  ODG[["TEMPLATES"]] <- lapply(ODG[["TEMPLATES"]], fill_template, values = unclass(ODG$CHUNK_LABEL))

  ODG
})

#' @param x Typed file name, or `NULL`.
#' @return A sanitized filename or default if it fails.
#' @keywords internal
#' @noRd
sanitize_odg_file_name <- function(x) {
  if (!checkmate::test_string(x, na.ok = FALSE)) {
    x <- ""
  }
  x <- trimws(x)
  x <- sub("\\.(zip|pdf|rmd|tex)$", "", x, ignore.case = TRUE)
  x <- gsub("[^A-Za-z0-9_-]+", "_", x, perl = TRUE)
  x <- sub("^-", "_", x)
  x <- substr(x, 1L, ODG$FILE_NAME$MAX_CHARS)
  if (tolower(x) %in% ODG$FILE_NAME$RESERVED) {
    x <- paste0(x, "_")
  }
  if (nzchar(x)) x else ODG$FILE_NAME$DEFAULT
}

#' Join strings into a single string, separated by blank lines
#'
#' Each piece becomes its own Markdown/LaTeX paragraph. Pieces should not pad
#' themselves with newlines, the separation is set here.
#'
#' @param ... Character vectors; each element is one piece. `NULL`s are dropped.
#' @return A single string.
#' @keywords internal
#' @noRd
paste_with_blank_lines <- function(...) {
  paste(c(...), collapse = "\n\n")
}

# TODO: An overkill but for the moment we depend on gt to print latex table
# IN the future we can do our own implementation
# call instead of copy otherwhise error of missing imports appear
#' @describeIn odg_exported_functions Escape text for LaTeX, also inside a pandoc `{=latex}` block: the characters
#'   `gt::escape_latex()` escapes, plus the backtick, as a line starting with three of them ends the block. Returns
#'   `text` escaped.
#' @param text `[character]` Text from the app or the data.
#' @export
odg_escape_latex <- function(text) {
  gsub("`", "\\textasciigrave{}", gt::escape_latex(text), fixed = TRUE)
}

#' Section header of an ODG element
#'
#' Ends in a blank line: `"chunk"` elements append their content to it directly.
#' @param x `[list]` ODG element with `module_name`, `label` and `is_first_module_element`.
#' @return `[character(1)]` The module name as a section, only for the module's first element, then the label as a
#'   subsection.
#' @keywords internal
#' @noRd
format_odg_element_header <- function(x) {
  paste_with_blank_lines(
    if (x[["is_first_module_element"]]) paste0("\\section{", odg_escape_latex(x[["module_name"]]), "}"),
    paste0("\\subsection{", odg_escape_latex(x[["label"]]), "}"),
    ""
  )
}

#' Formatters mapping an element kind to Rmd markup
#'
#' `ODG_ELEMENT_FORMATTERS[[kind]]` is a `function(x)`
#' taking a processed ODG element and returning markup. A `safe_list`
#' rather than a `poc()` since its entries are behavior (formatter functions),
#' not named constants — but the same fail-loudly-on-a-typo motivation applies
#' to `[[kind]]` lookups.
#' @keywords internal
#' @noRd
ODG_ELEMENT_FORMATTERS <- local({
  res <- safe_list()
  res[[ODG$ELEMENT_KIND$ERROR]] <- function(x) {
    paste_with_blank_lines(
      format_odg_element_header(x),
      paste0("```{=latex}\n\\alertwarning{", odg_escape_latex(x[["code"]]), "}\n```")
    )
  }
  # Chunks already hold their header, see `preprocess_odg_elements()`
  res[[ODG$ELEMENT_KIND$CHUNK]] <- function(x) {
    x[["code"]]
  }
  res
})

#' Assemble the final ODG .Rmd from preprocessed elements and precomputed sections
#'
#' @param selected_odg_elements List of preprocessed ODG elements (each with
#'   `kind`, `id`, `chunk_label`, `code`, `label`, `module_name`,
#'   `is_first_module_element`), in the order they should appear.
#' @param data_code R code of the data source chunk, as returned by `build_odg_data_code()`.
#' @param sections Named list with `date`, `hardcoded_hash`, `dynamic_hash`,
#'   `filter_txt`, `filter_reference` markdown sections.
#' @param templates Named list with `header`, `session_info`, `footer` templates.
#' @return The full .Rmd document, as a single string.
#' @keywords internal
#' @noRd
build_odg_rmd <- function(selected_odg_elements, data_code, sections, templates) {
  checkmate::assert_list(sections)
  checkmate::assert_names(
    names(sections),
    permutation.of = c("date", "hardcoded_hash", "dynamic_hash", "filter_txt", "filter_reference")
  )
  checkmate::assert_list(templates)
  checkmate::assert_names(names(templates), permutation.of = c("header", "session_info", "footer"))
  pieces <- c(sections, templates)
  for (name in names(pieces)) {
    checkmate::assert_string(pieces[[name]], .var.name = name)
  }

  formatted_elements <- character(length(selected_odg_elements))
  for (idx in seq_along(selected_odg_elements)) {
    curr_el <- selected_odg_elements[[idx]]
    log_inform(paste0("Processing idx: ", idx))
    formatted_elements[[idx]] <- ODG_ELEMENT_FORMATTERS[[curr_el[["kind"]]]](curr_el)
  }

  paste_with_blank_lines(
    templates[["header"]],
    paste0("```{r ", ODG$CHUNK_LABEL$DATA_SOURCE, "}\n", data_code, "\n```"),
    "\\pagestyle{headings}",
    formatted_elements,
    "\\pagestyle{plain}",
    "# Data source",
    sections[["date"]],
    sections[["hardcoded_hash"]],
    sections[["dynamic_hash"]],
    sections[["filter_txt"]],
    sections[["filter_reference"]],
    templates[["session_info"]],
    templates[["footer"]],
    ""
  )
}

#' Content hash per dataset
#'
#' @param dataset_list Named list of data.frames.
#' @return Named character vector, one hash per dataset.
#' @keywords internal
#' @noRd
hash_dataset_list <- function(dataset_list) {
  vapply(dataset_list, digest::digest, character(1), algo = ODG$HASH_ALGO)
}

#' Markdown section listing the in-app content hash per dataset
#'
#' @param dataset_hashes Named character vector, as returned by `hash_dataset_list()`.
#' @return The markdown section, as a single string.
#' @keywords internal
#' @noRd
build_hardcoded_hash_section <- function(dataset_hashes) {
  section <- "## Hardcoded Data hash:"
  for (idx in seq_along(dataset_hashes)) {
    section <- paste_with_blank_lines(
      section,
      paste0(" **name**: `", names(dataset_hashes)[[idx]], "` **hash**: ", dataset_hashes[[idx]])
    )
  }
  note <- paste(
    "These hashes are calculated in-app, they correspond to the data loaded in the app",
    "that created this output documentation."
  )
  paste_with_blank_lines(section, note)
}

#' @describeIn odg_exported_functions Apply the subgroups of the app to the dataset list of the ODG document, with
#'   `apply_subgroups()`. Applies the subgroups the app applied, and stops if any of them fails. Those the app could
#'   not apply are left out, with a warning. Returns the dataset list with the subgroups.
#' @param incorrect_subgroups `[character(n)]` Subgroups the app could not apply.
#' @export
odg_apply_subgroups <- function(
  dataset_list,
  subject_filter_dataset_name,
  filter_key_var,
  subgroups,
  incorrect_subgroups
) {
  # Left out even if the data of this document could take them: the document must hold the same data as the app
  for (name in incorrect_subgroups) {
    warning(sprintf("Subgroup `%s` is left out, as the app could not apply it", name), call. = FALSE)
  }
  applied_in_app <- subgroups[setdiff(names(subgroups), incorrect_subgroups)]

  res_apply_subgroups <- apply_subgroups(dataset_list, subject_filter_dataset_name, filter_key_var, applied_in_app)
  # The document reloads the data with `load_fn`, which may return different data than the app holds
  failed <- res_apply_subgroups[["result"]][["incorrect_subgroups"]]
  if (length(failed) > 0) {
    stop(paste(
      "Subgroups applied in the app cannot be applied to the data loaded for this document,",
      "it may differ from the data in the app:",
      paste(res_apply_subgroups[["error_list"]]$get_messages(), collapse = "; ")
    ))
  }
  res_apply_subgroups[["result"]][["dataset_list"]]
}

#' @describeIn odg_exported_functions The `unfiltered_dataset_list_with_filter_info` of the ODG document, as the
#'   reactive of the same name computes it in the app. Stops if the filter has errors. Returns that reactive's list.
#' @param unfiltered_dataset_list Dataset list with the subgroups, before the filter.
#' @export
odg_unfiltered_dataset_list_with_filter_info <- function(unfiltered_dataset_list, filter_info) {
  # The app does not generate the document while its filter has errors. The document reloads the data with `load_fn`,
  # which may return different data than the app holds, e.g. without a filtered variable
  if (filter_info[["error_list"]]$any()) {
    stop(paste(
      "The filter cannot be applied to the data loaded for this document,",
      "it may differ from the data in the app:",
      paste(filter_info[["error_list"]]$get_messages(), collapse = "; ")
    ))
  }
  new_unfiltered_dataset_list_with_filter_info(
    unfiltered_dataset_list,
    filter_info[["result"]][["filter_info"]]
  )
}

#' Format the R code shown in the ODG report with air
#'
#' air is looked up in the `dv_odg_air_path` option, then in the `DV_ODG_AIR_PATH` environment variable, then on the
#' `PATH`.
#'
#' @param text `[character]` R code, one or more lines.
#' @return `[character]` Formatted code, one element per line, or `text` unchanged if air is not found or fails.
#' @keywords internal
#' @noRd
format_odg_code <- function(text) {
  candidates <- c(getOption(ODG$AIR_PATH$OPTION, ""), Sys.getenv(ODG$AIR_PATH$ENV_VAR), unname(Sys.which("air")))
  true_candidates <- candidates[file.exists(candidates)]
  if (!length(true_candidates)) {
    return(text)
  }

  air_path <- true_candidates[[1]]

  # A fresh dir with its own air.toml, so air does not pick up any other config
  work_dir <- tempfile("odg_air_")
  dir.create(work_dir)
  on.exit(unlink(work_dir, recursive = TRUE), add = TRUE)
  writeLines(c("[format]", "line-width = 80"), file.path(work_dir, "air.toml"))
  stderr_path <- file.path(work_dir, "stderr")

  formatted <- suppressWarnings(system2(
    air_path,
    c("format", "--stdin-file-path", shQuote(file.path(work_dir, "code.R"))),
    input = text,
    stdout = TRUE,
    stderr = stderr_path
  ))
  status <- attr(formatted, "status")
  if (!is.null(status)) {
    msg <- c(sprintf("air exited with status %d, the code is left unformatted", status), readLines(stderr_path))
    log_warn(paste(msg, collapse = "\n"))
    return(text)
  }
  formatted
}

#' Deparse a value for the ODG document with its names escaped
#'
#' `deparse1()` without `"niceNames"`. Every value the app writes into the document MUST through it.
#'
#' @details
#' `"niceNames"` quotes non-syntactic names without escaping them. For example, parse(text = deparse1(list(`x"` = 1)))
#' fails because during the `deparse1` it becomes `list("x"" = 1)`.
#'
#' This can become a vector of attack, as well as a source of errors, for names that contains quotes or backquotes.
#' see deparse1(list(`x" = 1+1, "y` = 1)) where arbitrary code can be executed. Without "niceNames" the only cost
#' is that values are slightly less readable in the final code, which is something that can be challenged in the future.
#'
#' `backtick = TRUE` and `control = "all"` don't escape names either
#' Escaping then manually implies taken into account nested lists which should not be complicated but currently
#' seems not necessary.
#'
#' @param x Value to write.
#' @param collapse `[character(1)]` Joins the lines of `deparse()`.
#' @return `[character(1)]` R code that evaluates to `x`.
#' @keywords internal
#' @noRd
deparse_safe_names <- function(x, collapse = " ") {
  deparse1(x, collapse = collapse, control = c("keepNA", "keepInteger", "showAttributes"))
}

#' R code of the data source chunk, rebuilding the dataset lists of the app in the document
#'
#' Values from the app are written as R literals, see "Precision of the values written into the document" in
#' `vignette("odg")`.
#'
#' @param load_fn `[function()]` `load_fn` of the dataset list. Written without its environment.
#' @param dataset_list_name `[character(1)]`
#' @param subject_filter_dataset_name `[character(1)]`
#' @param filter_key_var `[character(1)]`
#' @param subgroups `[list]` Subgroups of the session, as passed to `apply_subgroups()`.
#' @param incorrect_subgroups `[character(n)]` Subgroups the app could not apply.
#' @param filter_json `[character(1)]` Filter state as the app received it.
#' @return `[character(1)]` R code defining the dataset list variables of `ODG$VARNAME`.
#' @keywords internal
#' @noRd
build_odg_data_code <- function(
  load_fn,
  dataset_list_name,
  subject_filter_dataset_name,
  filter_key_var,
  subgroups,
  incorrect_subgroups,
  filter_json
) {
  template <- r"--(
{{FILTER_KEY_VAR}} <- {{FILTER_KEY}}

{{DATASET_LIST_VAR}} <- local({
  {{DATASET_LIST_NAME_VAR}} <- {{DATASET_LIST_NAME}}
  {{DATASET_LIST_FN_VAR}} <- {{DATASET_LIST_FN}}
  {{DATASET_LIST_VAR}} <- dv.manager::prepare_dataset_list({{DATASET_LIST_FN_VAR}}(), {{DATASET_LIST_NAME_VAR}})

  dv.manager::odg_apply_subgroups(
    dataset_list = {{DATASET_LIST_VAR}},
    subject_filter_dataset_name = {{SUBJECT_FILTER_DATASET_NAME}},
    filter_key_var = {{FILTER_KEY_VAR}},
    subgroups = {{SUBGROUPS}},
    incorrect_subgroups = {{INCORRECT_SUBGROUPS}}
  )
})

{{FILTER_JSON_VAR}} <- {{FILTER_JSON}}

{{FILTER_INFO_VAR}} <- dv.manager::filter_info_from_json(
  {{DATASET_LIST_VAR}},
  {{FILTER_JSON_VAR}},
  {{FILTER_KEY_VAR}}
)

{{UNFILTERED_INFO_DATASET_LIST_VAR}} <- dv.manager::odg_unfiltered_dataset_list_with_filter_info(
  {{DATASET_LIST_VAR}},
  {{FILTER_INFO_VAR}}
)

{{FILTERED_DATASET_LIST_VAR}} <- dv.manager::get_filtered_dataset_list(
  {{DATASET_LIST_VAR}},
  {{FILTER_INFO_VAR}}[["result"]][["filter_info"]]
)
)--"

  code <- fill_template(
    template,
    list(
      FILTER_KEY_VAR = ODG$VARNAME$FILTER_KEY,
      DATASET_LIST_VAR = ODG$VARNAME$DATASET_LIST,
      DATASET_LIST_NAME_VAR = ODG$VARNAME$DATASET_LIST_NAME_,
      DATASET_LIST_FN_VAR = ODG$VARNAME$DATASET_LIST_FN_,
      FILTER_JSON_VAR = ODG$VARNAME$FILTER_JSON,
      FILTER_INFO_VAR = ODG$VARNAME$FILTER_INFO,
      UNFILTERED_INFO_DATASET_LIST_VAR = ODG$VARNAME$UNFILTERED_INFO_DATASET_LIST,
      FILTERED_DATASET_LIST_VAR = ODG$VARNAME$FILTERED_DATASET_LIST,
      FILTER_KEY = deparse_safe_names(filter_key_var),
      DATASET_LIST_NAME = deparse_safe_names(dataset_list_name),
      DATASET_LIST_FN = deparse_safe_names(load_fn, collapse = "\n"),
      SUBJECT_FILTER_DATASET_NAME = deparse_safe_names(subject_filter_dataset_name),
      SUBGROUPS = deparse_safe_names(subgroups),
      INCORRECT_SUBGROUPS = deparse_safe_names(incorrect_subgroups),
      FILTER_JSON = deparse_safe_names(filter_json)
    )
  )
  paste(format_odg_code(code), collapse = "\n")
}

#' Markdown section recomputing each dataset's hash at render time
#'
#' @param in_app_hashes Named character vector, `hash_dataset_list()` of the dataset list loaded in the app.
#' @return The markdown section, as a single string.
#' @keywords internal
#' @noRd
build_dynamic_hash_section <- function(in_app_hashes) {
  checkmate::assert_character(in_app_hashes, any.missing = FALSE, names = "unique")

  template <- r"--(## Dynamic Data hash:

```{r {{DYNAMIC_DATA_HASH}}, echo = FALSE, results='asis'}
local({
  in_app_hash <- {{IN_APP_HASH}}
  not_found <- "Dataset not found"
  for (name in union(names({{DATASET_LIST_VAR}}), names(in_app_hash))) {
    hash <- if (name %in% names({{DATASET_LIST_VAR}})) {
      digest::digest({{DATASET_LIST_VAR}}[[name]], algo = {{HASH_ALGO}})
    } else {
      not_found
    }
    expected_hash <- if (name %in% names(in_app_hash)) in_app_hash[[name]] else not_found
    line <- sprintf("\n\n **name**: `%s` **hash**: %s", name, hash)
    if (!identical(hash, expected_hash)) {
      line <- paste0(
        "\n\n```{=latex}\n\\begin{alertdanger}\n```",
        "\n\n **Hash mismatch**: the data used to generate this document is not the data loaded in the app.",
        line,
        sprintf(" **in-app hash**: %s", expected_hash),
        "\n\n```{=latex}\n\\end{alertdanger}\n```"
      )
    }
    cat(line)
  }
})
```

These hashes are calculated while generating the output documentation and checked against those in the
**Hardcoded Data hash** section. Any mismatch is highlighted.)--"

  fill_template(
    template,
    list(
      DYNAMIC_DATA_HASH = ODG$CHUNK_LABEL$DYNAMIC_DATA_HASH,
      DATASET_LIST_VAR = ODG$VARNAME$DATASET_LIST,
      IN_APP_HASH = deparse_safe_names(in_app_hashes),
      HASH_ALGO = deparse_safe_names(ODG$HASH_ALGO)
    )
  )
}

#' Markdown section with the date range and per-dataset modification times
#'
#' A dataset may carry no `meta$mtime`: its modification time prints no available message, as a
#' bare `NULL` would collapse the whole `sprintf()` to `character(0)`, dropping
#' that dataset's line entirely, and `format(NULL)` prints `"NULL"`.
#'
#' @return The markdown section, as a single string.
#' @keywords internal
#' @noRd
build_date_section <- function() {
  template <- r"--(
## Data Modification Dates:

 **Date range**:

`r dv.manager::format_date_range(attr({{DATASET_LIST_VAR}}, "date_range"))`

```{r {{DATA_MODIFICATION_DATES}}, echo = FALSE, results='asis'}
local({
  for (idx in seq_along({{DATASET_LIST_VAR}})) {
    mtime <- attr({{DATASET_LIST_VAR}}[[idx]], "meta")[["mtime"]]
    mtime <- if (is.null(mtime)) "Time not available" else format(mtime)
    cat(sprintf(
      "\n\n **name**: `%s` **modification time**: %s",
      names({{DATASET_LIST_VAR}})[[idx]],
      mtime
    ))
  }
})
```

These dates are calculated while generating the output documentation.
)--"

  fill_template(
    template,
    list(
      DATASET_LIST_VAR = ODG$VARNAME$DATASET_LIST,
      DATA_MODIFICATION_DATES = ODG$CHUNK_LABEL$DATA_MODIFICATION_DATES
    )
  )
}

#' Markdown section printing the filter description in a verbatim block
#'
#' Defines the `ODG$VARNAME$FILTER_TXT_TREE_` variable of the document, `txt_tree_from_filter_info()`'s
#' `list(txt =, references =)`, which `build_filter_reference_section()` reads.
#'
#' @return The markdown section, as a single string.
#' @keywords internal
#' @noRd
build_filter_txt_section <- function() {
  # The tree variable is not in a local block because the reference section reads it later

  # This block is wrapped in "\begin{verbatim}"" it is possible to break the block, or inject some code by closing it early
  # The way to close it is using "\end{verbatim}" and other variations in some of the fields, either value or name.
  # As the number of variations (pandoc + LaTeX have opinions on when to end the block) is wide and may change
  # across versions, We go a strict, but simple,
  # route by replacing all "\" characters with "/". We assume a low prevalence of this character in general less
  # in a filter and less in an ODG document so the impact should be minimal. Nonetheless we include a warning in the
  # section when this replacement takes place.

  template <- r"--(## Filters:

```{r {{FILTER_TXT}}, echo = FALSE, results='asis'}
{{FILTER_TXT_TREE_VAR}} <- dv.manager::txt_tree_from_filter_info(
  {{DATASET_LIST_VAR}},
  {{FILTER_INFO_VAR}}[["result"]][["filter_info"]],
  {{FILTER_JSON_VAR}}
)
local({
  txt <- {{FILTER_TXT_TREE_VAR}}[["txt"]]
  if (grepl("\\", txt, fixed = TRUE)) {
    cat("Note: backslashes (`\\`) in the filter description are printed as slashes (`/`).\n\n")
  }
  cat("\\begin{verbatim}", gsub("\\", "/", txt, fixed = TRUE), "\\end{verbatim}", sep = "\n")
})
```

An explicit call to the filter and parameters used can be found in the code that accompanies this output
documentation. Range bounds marked {{ROUNDED_BOUND}} are printed with 15 significant digits, the filter applies their
exact value. Check the code in the Rmd to see the exact value applied.)--"

  fill_template(
    template,
    list(
      FILTER_TXT = ODG$CHUNK_LABEL$FILTER_TXT,
      FILTER_TXT_TREE_VAR = ODG$VARNAME$FILTER_TXT_TREE_,
      DATASET_LIST_VAR = ODG$VARNAME$DATASET_LIST,
      FILTER_INFO_VAR = ODG$VARNAME$FILTER_INFO,
      FILTER_JSON_VAR = ODG$VARNAME$FILTER_JSON,
      ROUNDED_BOUND = ODG$MSG$ROUNDED_BOUND
    )
  )
}

#' Markdown section printing the filter reference list
#'
#' Reads the `ODG$VARNAME$FILTER_TXT_TREE_` variable `build_filter_txt_section()` defines.
#'
#' @return The markdown section, as a single string.
#' @keywords internal
#' @noRd
build_filter_reference_section <- function() {
  # The `{=latex}` block keeps pandoc from reading the printed references as markdown. Escaped values reach LaTeX
  # untouched: they print exactly as selected and wrap like regular text

  template <- r"--(
# Filter references:

```{=latex}

```{r {{FILTER_REFERENCE_LIST}}, echo = FALSE, results='asis'}
local({
  references <- {{FILTER_TXT_TREE_VAR}}[["references"]]
  if (length(references) == 0) {
    cat("No references found")
  } else {
    entries <- character(length(references))
    for (idx in seq_along(references)) {
      values <- paste0(
        "\\texttt{\"",
        dv.manager::odg_escape_latex(as.character(references[[idx]])),
        "\"}",
        collapse = " "
      )
      entries[[idx]] <- sprintf("\\textbf{Reference (%d):}\\\\\n%s", idx, values)
    }
    cat(sprintf("\\begin{flushleft}\n%s\n\\end{flushleft}", paste(entries, collapse = "\n\n")))
  }
})
```

```
)--"

  fill_template(
    template,
    list(
      FILTER_REFERENCE_LIST = ODG$CHUNK_LABEL$FILTER_REFERENCE_LIST,
      FILTER_TXT_TREE_VAR = ODG$VARNAME$FILTER_TXT_TREE_
    )
  )
}

#' Problems with the shape of the `codegen` of an ODG element
#'
#' @param codegen `codegen` entry of an ODG element.
#' @return `[character(0|1)]` What is wrong, empty if `codegen[[ODG$OUTPUT_FORMAT$PDF]]` is a `function(header)`.
#' @keywords internal
#' @noRd
check_odg_codegen <- function(codegen) {
  chunk <- if (is.list(codegen)) codegen[[ODG$OUTPUT_FORMAT$PDF]] else NULL
  if (!is.function(chunk) || !"header" %in% names(formals(chunk))) {
    return(sprintf(
      "`codegen` must be a list with a `%s` entry that is a `function(header)` returning Rmd markup",
      ODG$OUTPUT_FORMAT$PDF
    ))
  }
  character(0)
}

#' Preprocess ODG elements, in the order given
#'
#' The `codegen[[ODG$OUTPUT_FORMAT$PDF]]` of an element is a chunk, a `function(header)` returning Rmd markup, which
#' is inserted verbatim and must contain `header`. A `codegen` that `check_odg_codegen()` refuses, a chunk that fails
#' and a chunk that returns anything other than a single non-NA string become an error element.
#'
#' @param odg_elements List of the flattened ODG elements to include; the caller
#'   filters out unselected ones.
#' @return Unnamed list of preprocessed elements: each with `codegen`
#'   dropped and `code` and `kind` (one of `ODG$ELEMENT_KIND`) added.
#' @keywords internal
#' @noRd
preprocess_odg_elements <- function(odg_elements) {
  res <- vector(mode = "list", length = length(odg_elements))
  for (idx in seq_along(odg_elements)) {
    log_inform(sprintf("Preprocessing element (%d)", idx))
    odg_element <- odg_elements[[idx]]
    log_inform(paste0("Processing:", odg_element[["id"]]))

    # Also checked when the session starts
    codegen_problems <- check_odg_codegen(odg_element[["codegen"]])

    if (length(codegen_problems) > 0) {
      code <- paste("Error creating", odg_element[["id"]], codegen_problems)
      kind <- ODG$ELEMENT_KIND$ERROR
    } else {
      chunk <- odg_element[["codegen"]][[ODG$OUTPUT_FORMAT$PDF]]
      # The chunk places the header itself, e.g. after a `\beginwidepage` whose `\clearpage` would otherwise strand it
      chunk_code <- try(chunk(header = format_odg_element_header(odg_element)), silent = TRUE)
      if (!inherits(chunk_code, "try-error")) {
        if (checkmate::test_string(chunk_code)) {
          code <- chunk_code
          kind <- ODG$ELEMENT_KIND$CHUNK
        } else {
          code <- paste0(
            "Error creating ",
            odg_element[["id"]],
            " `chunk` must return a single string, it returned ",
            class(chunk_code)[[1]],
            " of length ",
            length(chunk_code)
          )
          kind <- ODG$ELEMENT_KIND$ERROR
        }
      } else {
        code <- paste("Error creating", odg_element[["id"]], attr(chunk_code, "condition")[["message"]])
        kind <- ODG$ELEMENT_KIND$ERROR
      }
    }

    odg_element[["codegen"]] <- NULL
    odg_element[["code"]] <- code
    odg_element[["kind"]] <- kind

    log_inform(paste0("Preprocessed:", odg_element[["id"]]))
    res[[idx]] <- odg_element
  }
  res
}

#' Build the ODG selection modal
#'
#' @param odg_elements Named list of all flattened ODG elements
#'   (keyed by id), each with `module_id`, `module_name`, `label`, `info`,
#'   `is_first_module_element`.
#' @param ns Namespacing function for input/output ids.
#' @param selected_tab Module id whose outputs are checked by default, or `NA`
#'   (default) or `NULL` (the tab input is not set yet) to check all of them. Every module is listed either way.
#' @param file_name Initial value of the file name field; empty shows the default as placeholder.
#' @return `list(modal_dialog =, selected =)`: the modal UI, and a named
#'   logical vector (keyed by element id) of which elements are checked by
#'   default. The modal shows one switch per module, keyed by module id, so a
#'   switch event covers every element of that module.
#' @keywords internal
#' @noRd
build_odg_modal_ui <- function(odg_elements, ns, selected_tab = NA, file_name = "") {
  log_inform(paste("Preselecting", selected_tab, "tab elements in menu"))

  switches <- list()
  selected <- logical(length(odg_elements))
  names(selected) <- names(odg_elements)
  select_all <- is.null(selected_tab) || is.na(selected_tab)

  for (curr_el in odg_elements) {
    is_selected <- select_all || curr_el[["module_id"]] == selected_tab
    selected[[curr_el[["id"]]]] <- is_selected

    if (!curr_el[["is_first_module_element"]]) {
      next
    } # a single switch toggles all the outputs of a module

    switches[[length(switches) + 1]] <- shiny::div(
      class = "form-check form-switch",
      shiny::tags[["label"]](
        class = "form-check-label",
        shiny::tags[["input"]](
          class = "form-check-input",
          type = "checkbox",
          role = "switch",
          checked = if (is_selected) NA else NULL,
          onchange = sprintf(
            # selection is reset when modal opens, same value is sent twice
            "Shiny.setInputValue('%s', {value: this.checked, id: '%s'}, {priority: 'event'});",
            escape_js_string(ns(ODG$ID$ODG_MENU_SELECTION)),
            escape_js_string(curr_el[["module_id"]])
          )
        ),
        curr_el[["module_name"]]
      )
    )
  }

  if (length(switches) > 0) {
    body_ui <- list(
      do.call(bslib::card, c(list(bslib::card_header(ODG$MSG$OUTPUTS_CARD)), switches)),
      bslib::card(
        bslib::card_header(ODG$MSG$FILE_NAME_CARD),
        shiny::textInput(
          ns(ODG$ID$FILE_NAME),
          label = NULL,
          value = file_name,
          width = "100%",
          placeholder = ODG$FILE_NAME$DEFAULT
        )
      )
    )
    download_button <- shiny::downloadButton(ns(ODG$ID$ODG_CODE), ODG$MSG$ODG_BUTTON)
  } else {
    body_ui <- list(bslib::card(bslib::card_header(ODG$MSG$NOTHING_TO_GENERATE)))
    download_button <- NULL
  }

  list(
    modal_dialog = shiny::modalDialog(
      shiny::div(
        class = "d-flex flex-column vh-25",
        style = "max-height: 90vh",
        shiny::div(
          class = "overflow-auto flex-grow-1 p-3 min-h-0",
          body_ui
        ),
        download_button
      ),
      easyClose = TRUE,
      footer = NULL
    ),
    selected = selected
  )
}

#' @describeIn odg_exported_functions Namespace of helpers that write LaTeX tables, for chunks that print tables in the
#'   PDF.
#' @export
utils_latex_tables <- local({
  # Workaround for gt versions predating the latex.header_repeat tab_options()
  # nolint start
  # Usage: gt(tbl) |> tab_options(latex.use_longtable = TRUE) |> as_latex() |>
  # latex.header_repeat()
  # nolint end
  # In specific environments we won't have access to gt (>=1.3.0)
  # To be removed when the access if granted
  latex_header_repeat <- function(x) {
    attrs <- attributes(x)
    txt <- as.character(x)
    stopifnot(length(txt) == 1) # only single latex output, avoid other gt objects
    if (!grepl("\\\\endhead", txt)) {
      # the midrule line has trailing spacing in some gt versions
      txt <- sub("(\\\\midrule[^\n]*\n)", "\\1\\\\endhead\n", txt)
    }
    # as.character() drops knit_meta (gt's latex_dependency list), so knitr
    # emits no \usepackage lines -- fails with "Environment longtable undefined"
    attributes(txt) <- attrs
    class(txt) <- "knit_asis"
    txt
  }

  # gt escapes any backslash in cols_label(), and LaTeX cells can't have real
  # line breaks anyway -- so headers (name over label) are built as nested
  # tabulars, marked with control chars here and expanded after as_latex() runs.
  HDR_OPEN <- "\x1e" # ASCII record separator: wraps header
  HDR_BRK <- "\x1d" # ASCII group separator: name[HDR_BRK](label)
  PEN_BRK <- HDR_BRK

  header_labels <- function(data, columns = names(data)) {
    labels <- get_lbls(data)[columns]
    labels[vapply(labels, is.null, logical(1))] <- "No Label"
    labels <- unlist(labels)
    align <- ifelse(
      vapply(columns, function(cl) is.numeric(data[[cl]]), logical(1)),
      "r",
      "l"
    )
    stats::setNames(
      paste0(HDR_OPEN, align, columns, HDR_BRK, "(", labels, ")", HDR_OPEN),
      columns
    )
  }

  latex_break_headers <- function(x) {
    attrs <- attributes(x)
    txt <- gsub(
      paste0(HDR_OPEN, "(.)(.*?)", HDR_BRK, "(.*?)", HDR_OPEN),
      "\\\\begin{tabular}[b]{@{}\\1@{}} \\\\textbf{\\2} \\\\\\\\ \\3 \\\\end{tabular}",
      as.character(x),
      perl = TRUE
    )
    # Check those marker do not appear in the body
    stopifnot(!grepl(paste0("[", HDR_OPEN, HDR_BRK, "]"), txt))
    attributes(txt) <- attrs
    txt
  }

  USE_TABLE_ESTIMATION_WIDTH <- 0L

  # Listing text cells longer than CELL_LINE_CHARS wrap at approximately that many characters,
  # Latex rules dictate the breaking in words, lines, etc. So each line will have at most those characters but
  # usually less. See `\longcell` in header.tex.
  # Those longer than MAX_CELL_CHARS are also cut and linked to a note, below the table, that holds the whole text.
  # This limit is strict as it does not depend on latex rules, but is a still replacement in R.
  CELL_LINE_CHARS <- 50L
  MAX_CELL_CHARS <- 200L

  # PDF text string, so any text can go in a PDF dictionary untouched by LaTeX
  pdf_hex_string <- function(x) {
    vapply(
      x,
      function(s) {
        bytes <- iconv(enc2utf8(s), from = "UTF-8", to = "UTF-16BE", toRaw = TRUE)[[1]]
        paste0("<FEFF", paste(as.character(bytes), collapse = ""), ">")
      },
      character(1),
      USE.NAMES = FALSE
    )
  }

  add_penalty_latex_text <- function(x) {
    # Places a placeholder between the characters of each word that is a candidate for breaking
    x <- gsub("(?<=\\S)(?=\\S)", PEN_BRK, x, perl = TRUE)
    x <- gt::escape_latex(x)
    x <- gsub(PEN_BRK, "\\penalty50\\relax{}", x, fixed = TRUE)
    x <- gsub("\n", "\\newline{}", x, fixed = TRUE)
  }

  # Replaces the long text cells of `body` by their LaTeX, flagged in `is_latex`. The cut ones are numbered in reading
  # order and their `notes` follow the table. `id` must be unique in the document, it prefixes the link targets.
  latex_long_cells <- function(body, id) {
    is_text <- vapply(body, function(col) is.character(col) || is.factor(col), logical(1))
    body[is_text] <- lapply(body[is_text], as.character)

    # Long cells will be latex
    is_latex <- matrix(FALSE, nrow(body), ncol(body))
    for (col in which(is_text)) {
      is_latex[, col] <- !is.na(body[[col]]) & nchar(body[[col]]) > CELL_LINE_CHARS
    }
    cells <- which(is_latex, arr.ind = TRUE)

    # To reading order
    cells <- cells[order(cells[, "row"], cells[, "col"]), , drop = FALSE]

    full_text <- character(0)
    for (i in seq_len(nrow(cells))) {
      row <- cells[[i, "row"]]
      col <- cells[[i, "col"]]
      text <- body[[col]][[row]]
      cell <- add_penalty_latex_text(text)
      # Is not the same > CELL_LINE_CHARS which define a long cell, than > MAX_CELL_CHARS which define a note
      if (nchar(text) > MAX_CELL_CHARS) {
        full_text <- c(full_text, text)
        k <- length(full_text)
        mark <- sprintf("[%d]", k)
        # The ellipsis and the mark count towards MAX_CELL_CHARS, else they spill onto a line of their own. No trailing
        # blank, it would let them break away from the text
        abridged_text <- trimws(substr(text, 1, MAX_CELL_CHARS - 1L - nchar(mark)), which = "right")
        # The note links back to the start of the cell
        cell <- sprintf(
          "\\longcellanchor{%s-cell-%d}%s\u2026\\longcellmark{%s-note-%d}{%s}{%s}",
          id,
          k,
          add_penalty_latex_text(abridged_text),
          id,
          k,
          mark,
          pdf_hex_string(text)
        )
      }
      body[[col]][[row]] <- sprintf("\\longcell{%d}{%s}", CELL_LINE_CHARS, cell)
    }

    notes <- character(0)
    # Tooltip notes depend on the visualizer, Adobe, Okular support them, usually browsers do not. Nothing we can do on
    # our side
    if (length(full_text) > 0) {
      k <- seq_along(full_text)
      # In an environment so internals do not affect other groups
      notes <- paste0(
        "\\begin{longcellnotes}\n",
        paste(
          sprintf(
            "\\longcellnote{%s-note-%d}{%s-cell-%d}{[%d]}{%s}",
            id,
            k,
            id,
            k,
            k,
            add_penalty_latex_text(full_text)
          ),
          collapse = "\n"
        ),
        "\n\\end{longcellnotes}\n"
      )
    }

    list(body = body, is_latex = is_latex, notes = notes)
  }

  # `long_cell_id`: when given, long text cells are wrapped, cut and linked to notes, see `latex_long_cells()`
  gt_latex_table <- function(data, columns = names(data), long_cell_id = NULL) {
    body <- as.data.frame(data)[, columns, drop = FALSE]
    # gt latex output prints dates and POSIX as numbers instead of formatting them
    # until fixed we do it by ourselves
    is_date <- vapply(body, function(col) inherits(col, c("Date", "POSIXt")), logical(1))
    body[is_date] <- lapply(body[is_date], format)
    is_latex <- matrix(FALSE, nrow(body), ncol(body))
    notes <- character(0)
    if (!is.null(long_cell_id)) {
      long <- latex_long_cells(body, long_cell_id)
      body <- long[["body"]]
      is_latex <- long[["is_latex"]]
      notes <- long[["notes"]]
    }
    tbl <- gt::gt(body)
    for (col in which(colSums(is_latex) > 0)) {
      tbl <- gt::fmt_passthrough(tbl, columns = col, rows = which(is_latex[, col]), escape = FALSE)
    }
    tbl <- gt::cols_label(tbl, .list = as.list(header_labels(data, columns)))
    tbl <- gt::tab_options(
      tbl,
      latex.use_longtable = TRUE,
      table.font.size = gt::px(9)
    )
    tbl <- latex_header_repeat(latex_break_headers(gt::as_latex(tbl)))
    if (length(notes) > 0) {
      attrs <- attributes(tbl)
      tbl <- paste0(tbl, "\n\n", notes)
      attributes(tbl) <- attrs
    }
    tbl
  }

  poc(
    gt_latex_table = gt_latex_table,
    latex_header_repeat = latex_header_repeat,
    USE_TABLE_ESTIMATION_WIDTH = USE_TABLE_ESTIMATION_WIDTH,
    CELL_LINE_CHARS = CELL_LINE_CHARS,
    MAX_CELL_CHARS = MAX_CELL_CHARS
  )
})
