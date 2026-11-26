local({
  make_element <- function(chunk) {
    list(
      id = "mod1-el1",
      label = "Element 1",
      module_name = "Module 1",
      is_first_module_element = TRUE,
      codegen = list(pdf = chunk)
    )
  }

  # preprocess_odg_elements() is the only entry point now; this drives it
  # with a single element to exercise the per-element logic in isolation.
  preprocess_one <- function(el) {
    preprocess_odg_elements(list(el = el))[[1]]
  }

  test_that("preprocess_odg_elements reports an error when the element has no pdf chunk", {
    el <- make_element(NULL)

    res <- preprocess_one(el)

    expect_identical(res[["kind"]], ODG$ELEMENT_KIND$ERROR)
    expect_match(res[["code"]], "Not available in pdf format")
  })

  test_that("preprocess_odg_elements drops the codegen field and keeps the other element fields", {
    el <- make_element(function(header) "a plot")

    res <- preprocess_one(el)

    expect_false("codegen" %in% names(res))
    expect_identical(res[["id"]], "mod1-el1")
    expect_identical(res[["label"]], "Element 1")
    expect_identical(res[["module_name"]], "Module 1")
    expect_true(res[["is_first_module_element"]])
  })

  test_that("preprocess_odg_elements hands the formatted header to a chunk and keeps its markup", {
    el <- make_element(function(header) paste0(header, "chunk body"))

    res <- preprocess_one(el)

    header <- ODG_ELEMENT_FORMATTERS[["header"]](el)
    expect_identical(res[["kind"]], ODG$ELEMENT_KIND$CHUNK)
    expect_identical(res[["code"]], paste0(header, "chunk body"))
  })

  test_that("preprocess_odg_elements reports the error a chunk raises", {
    el <- make_element(function(header) stop("boom"))

    res <- preprocess_one(el)

    expect_identical(res[["kind"]], ODG$ELEMENT_KIND$ERROR)
    expect_match(res[["code"]], "boom")
  })

  test_that("preprocess_odg_elements reports an error when a chunk does not return a single string", {
    bad_returns <- list(NULL, character(0), c("a", "b"), NA_character_, 1)
    for (bad_return in bad_returns) {
      el <- make_element(function(header) bad_return)

      res <- preprocess_one(el)

      expect_identical(res[["kind"]], ODG$ELEMENT_KIND$ERROR)
      expect_match(res[["code"]], "`chunk` must return a single string")
    }
  })

  test_that("preprocess_odg_elements processes every element it is given, in order", {
    odg_elements <- list(
      c = list(id = "c", codegen = list(pdf = function(header) "C")),
      a = list(id = "a", codegen = list(pdf = function(header) "A")),
      b = list(id = "b", codegen = list(pdf = function(header) "B"))
    )

    res <- preprocess_odg_elements(odg_elements)

    expect_length(res, 3)
    expect_identical(vapply(res, `[[`, character(1), "id"), c("c", "a", "b"))
  })

  test_that("preprocess_odg_elements returns an empty list when given no elements", {
    expect_identical(preprocess_odg_elements(list()), list())
  })
})
