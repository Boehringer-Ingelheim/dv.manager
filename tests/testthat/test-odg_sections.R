local({
  test_that("build_hardcoded_hash_section lists a content hash per dataset", {
    dataset_list <- list(a = data.frame(x = 1:2), b = data.frame(y = "z"))
    expect_snapshot(cat(build_hardcoded_hash_section(hash_dataset_list(dataset_list))))
  })

  test_that("build_hardcoded_hash_section handles an empty dataset list", {
    expect_snapshot(cat(build_hardcoded_hash_section(hash_dataset_list(list()))))
  })

  build_dynamic_hash_section_for <- function(in_app_list) {
    build_dynamic_hash_section(hash_dataset_list(in_app_list))
  }

  # Run the generated chunk as the rendered document would, in `envir` standing in for the document's environment
  run_dynamic_hash_chunk <- function(section, dataset_list, envir = new.env()) {
    chunk <- regmatches(
      section,
      regexpr("(?s)```\\{r odg-dynamic_data_hash[^\n]*\n\\K.*?(?=\n```)", section, perl = TRUE)
    )
    envir[[ODG$VARNAME$DATASET_LIST]] <- dataset_list
    printed <- utils::capture.output(eval(parse(text = chunk), envir))
    paste(printed, collapse = "\n")
  }

  test_that("build_dynamic_hash_section emits an asis loop checking the dataset-list variable against the in-app hashes", {
    in_app_list <- list(a = data.frame(x = 1:2), b = data.frame(y = "z"))
    expect_snapshot(cat(build_dynamic_hash_section_for(in_app_list)))
  })

  test_that("build_dynamic_hash_section handles zero datasets", {
    section <- build_dynamic_hash_section_for(list())
    expect_snapshot(cat(section))
    expect_identical(run_dynamic_hash_chunk(section, list()), "")
  })

  test_that("the dynamic hash chunk highlights nothing when the data matches the in-app data", {
    dataset_list <- list(a = data.frame(x = 1:2), b = data.frame(y = "z"))
    printed <- run_dynamic_hash_chunk(build_dynamic_hash_section_for(dataset_list), dataset_list)
    expect_no_match(printed, "Hash mismatch")
    expect_no_match(printed, "alert")
  })

  test_that("the dynamic hash chunk handles dataset names with quotes, backslashes or backticks", {
    dataset_list <- stats::setNames(
      list(data.frame(x = 1), data.frame(y = 2), data.frame(z = 3)),
      c('a" = stop("injected"), "b', "c\\d", "e`f")
    )
    printed <- run_dynamic_hash_chunk(build_dynamic_hash_section_for(dataset_list), dataset_list)
    expect_no_match(printed, "Hash mismatch")
    expect_match(printed, "e`f", fixed = TRUE)
  })

  test_that("the dynamic hash chunk highlights changed datasets and those only one side has", {
    # `a` changed, `b` unchanged, `c` only in the app, `d` only in the document
    in_app_list <- list(a = data.frame(x = 1:3), b = data.frame(y = "z"), c = data.frame(w = 1))
    dataset_list <- list(a = data.frame(x = 1:2), b = data.frame(y = "z"), d = data.frame(v = 1))

    printed <- run_dynamic_hash_chunk(build_dynamic_hash_section_for(in_app_list), dataset_list)
    expect_snapshot(cat(printed))
  })

  test_that("the dynamic hash chunk leaves no variables behind in the document's environment", {
    # A mismatch, so every branch of the loop runs
    dataset_list <- list(a = data.frame(x = 1:2))
    envir <- new.env()
    section <- build_dynamic_hash_section_for(list(b = data.frame(y = 1)))
    run_dynamic_hash_chunk(section, dataset_list, envir)
    expect_identical(ls(envir, all.names = TRUE), ODG$VARNAME$DATASET_LIST)
  })

  # Run the code of the section as the rendered document would, `envir` standing in for the document's environment
  run_date_section <- function(envir) {
    section <- build_date_section()
    chunk <- regmatches(
      section,
      regexpr("(?s)```\\{r odg-data_modification_dates[^\n]*\n\\K.*?(?=\n```)", section, perl = TRUE)
    )
    inline <- regmatches(section, regexpr("`r \\K[^`]*", section, perl = TRUE))
    list(
      date_range = eval(parse(text = inline), envir),
      printed = trimws(paste(utils::capture.output(eval(parse(text = chunk), envir)), collapse = ""))
    )
  }

  test_that("build_date_section embeds the date range and a per-dataset modification-time loop", {
    expect_snapshot(cat(build_date_section()))

    dataset_list <- add_date_range(list(
      a = structure(data.frame(x = 1), meta = list(mtime = as.POSIXct("2026-01-01", tz = "UTC"))),
      b = structure(data.frame(x = 2), meta = list(mtime = as.POSIXct("2026-01-02", tz = "UTC")))
    ))
    res <- run_date_section(stats::setNames(list(dataset_list), ODG$VARNAME$DATASET_LIST))
    expect_identical(res[["date_range"]], "2026-Jan-01 (UTC) - 2026-Jan-02 (UTC)")
    expect_identical(
      res[["printed"]],
      "**name**: `a` **modification time**: 2026-01-01 **name**: `b` **modification time**: 2026-01-02"
    )
  })

  test_that("build_date_section shows the modification time as not available when meta is missing", {
    dataset_list <- add_date_range(list(a = data.frame(x = 1))) |> suppressWarnings()
    res <- run_date_section(stats::setNames(list(dataset_list), ODG$VARNAME$DATASET_LIST))
    expect_identical(res[["date_range"]], "Date unavailable")
    expect_identical(res[["printed"]], "**name**: `a` **modification time**: Time not available")
  })

  test_that("build_filter_txt_section prints the filter description in a verbatim block, without backslashes", {
    expect_snapshot(cat(build_filter_txt_section()))
  })

  # Run the generated chunk as the rendered document would, for a filter selecting `values` of `SEX`
  run_filter_txt_chunk <- function(values) {
    section <- build_filter_txt_section()
    chunk <- regmatches(section, regexpr("(?s)```\\{r odg-filter_txt[^\n]*\n\\K.*?(?=\n```)", section, perl = TRUE))
    adsl <- data.frame(USUBJID = c("S1", "S2"), SEX = c("F", "M"))
    attr(adsl, "meta") <- list(mtime = as.POSIXct("2026-01-01", tz = "UTC"))
    dataset_list <- prepare_dataset_list(list(adsl = adsl), "DL")
    filter_json <- as.character(jsonlite::toJSON(
      list(
        dataset_list_name = "DL",
        filters = list(
          datasets_filter = list(children = list()),
          subject_filter = list(
            children = list(list(
              kind = "filter",
              dataset = "adsl",
              operation = "select_subset",
              variable = "SEX",
              values = as.list(values),
              include_NA = FALSE
            ))
          )
        )
      ),
      auto_unbox = TRUE
    ))
    envir <- new.env()
    envir[[ODG$VARNAME$DATASET_LIST]] <- dataset_list
    envir[[ODG$VARNAME$FILTER_JSON]] <- filter_json
    envir[[ODG$VARNAME$FILTER_INFO]] <- filter_info_from_json(dataset_list, filter_json, "USUBJID")
    utils::capture.output(eval(parse(text = chunk), envir))
  }

  test_that("build_filter_txt_section prints backslashes as slashes, with a note before the description", {
    printed <- run_filter_txt_chunk(c("F", "a\\end{verbatim}b"))
    expect_match(printed[[1]], "^Note: backslashes .* are printed as slashes")
    block <- printed[seq(which(printed == "\\begin{verbatim}") + 1, which(printed == "\\end{verbatim}") - 1)]
    expect_false(any(grepl("\\", block, fixed = TRUE)))
    expect_true(any(grepl("a/end{verbatim}b", block, fixed = TRUE)))
  })

  test_that("build_filter_txt_section prints no note when the description has no backslash", {
    printed <- run_filter_txt_chunk("F")
    expect_identical(printed[[1]], "\\begin{verbatim}")
    expect_false(any(grepl("Note:", printed, fixed = TRUE)))
  })

  test_that("odg_escape_latex escapes LaTeX and the backticks that would end a `{=latex}` block", {
    expect_identical(
      odg_escape_latex(c("\\end{verbatim}", "```", "_%$#&~^")),
      c(
        "\\textbackslash{}end\\{verbatim\\}",
        "\\textasciigrave{}\\textasciigrave{}\\textasciigrave{}",
        "\\_\\%\\$\\#\\&\\textasciitilde{}\\textasciicircum{}"
      )
    )
  })

  test_that("build_filter_reference_section wraps the filter reference code so pandoc does not read it as markdown", {
    expect_snapshot(cat(build_filter_reference_section()))
  })

  test_that("build_filter_reference_section prints a fallback when there are no references", {
    section <- build_filter_reference_section()

    # Run the generated chunk as the rendered document would
    chunk <- regmatches(
      section,
      regexpr("(?s)```\\{r odg-filter_reference_list[^\n]*\n\\K.*?(?=\n```)", section, perl = TRUE)
    )
    printed <- utils::capture.output(
      eval(
        parse(text = chunk),
        stats::setNames(list(list(txt = "", references = list())), ODG$VARNAME$FILTER_TXT_TREE_)
      )
    )
    expect_identical(printed, "No references found")
  })
})
