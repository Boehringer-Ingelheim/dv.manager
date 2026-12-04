local({
  make_element <- function(
    id = "mod1-el1",
    kind = ODG$ELEMENT_KIND$CHUNK,
    label = "Element 1",
    module_name = "Module 1",
    is_first_module_element = TRUE,
    code = "1 + 1",
    chunk_label = id
  ) {
    list(
      id = id,
      chunk_label = chunk_label,
      kind = kind,
      code = code,
      label = label,
      module_name = module_name,
      is_first_module_element = is_first_module_element
    )
  }

  test_that("odg_element_formatters writes a section header only for the first element of a module", {
    header <- ODG_ELEMENT_FORMATTERS[["header"]]
    expect_snapshot(cat(header(make_element(is_first_module_element = TRUE))))
    expect_snapshot(cat(header(make_element(is_first_module_element = FALSE))))
  })

  test_that("odg_element_formatters inserts chunks as they are, they hold their own header", {
    out <- ODG_ELEMENT_FORMATTERS[[ODG$ELEMENT_KIND$CHUNK]](
      make_element(kind = ODG$ELEMENT_KIND$CHUNK, code = "chunk markup")
    )
    expect_identical(out, "chunk markup")
  })

  test_that("odg_element_formatters flags errors with alertwarning", {
    out <- ODG_ELEMENT_FORMATTERS[[ODG$ELEMENT_KIND$ERROR]](
      make_element(kind = ODG$ELEMENT_KIND$ERROR, code = "boom")
    )
    expect_snapshot(cat(out))
  })

  fixture_sections <- list(
    date = "FIXTURE_DATE_SECTION",
    hardcoded_hash = "FIXTURE_HARDCODED_HASH_SECTION",
    dynamic_hash = "FIXTURE_DYNAMIC_HASH_SECTION",
    filter_txt = "FIXTURE_FILTER_TXT_SECTION",
    filter_reference = "FIXTURE_FILTER_REFERENCE_SECTION"
  )

  fixture_templates <- list(
    header = "FIXTURE_HEADER_TEMPLATE",
    session_info = "FIXTURE_SESSION_INFO_TEMPLATE",
    footer = "FIXTURE_FOOTER_TEMPLATE"
  )

  test_that("build_odg_rmd assembles the document from all pieces, in order", {
    elements <- list(
      make_element(
        id = "mod1-el1",
        kind = ODG$ELEMENT_KIND$CHUNK,
        label = "Element 1",
        is_first_module_element = TRUE,
        code = "CHUNK MARKUP"
      ),
      make_element(
        id = "mod1-el2",
        kind = ODG$ELEMENT_KIND$ERROR,
        label = "Element 2",
        is_first_module_element = FALSE,
        code = "boom"
      )
    )

    rmd <- build_odg_rmd(
      selected_odg_elements = elements,
      data_code = "df <- load_data()\nfiltered_df <- filter_data(df)",
      sections = fixture_sections,
      templates = fixture_templates
    )

    expect_snapshot(rmd |> cat())
  })

  test_that("build_odg_rmd refuses sections and templates with a missing or misnamed piece", {
    build <- function(sections = fixture_sections, templates = fixture_templates) {
      build_odg_rmd(list(), "x <- 1", sections, templates)
    }
    misnamed <- fixture_templates
    names(misnamed)[names(misnamed) == "session_info"] <- "sessioninfo"

    expect_error(build(templates = misnamed), "session_info")
    expect_error(build(sections = fixture_sections[-1]), "date")
    expect_error(build(templates = utils::modifyList(fixture_templates, list(footer = c("a", "b")))), "footer")
  })
})
