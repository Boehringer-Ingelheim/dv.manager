# nolint start

test_that(
  vdoc[["add_spec"]](
    "get_range_date should return the earliest and latest date from a vector",
    c(specs$DATASETS$DATASET_LIST_MOD_DATE_RANGE)
  ),
  {
    get_date_range(
      list(
        a = lubridate::ymd_hms("2021-01-13 00:00:00"),
        b = lubridate::ymd_hms("2021-01-14 00:00:00"),
        c = lubridate::ymd_hms("2021-01-16 00:00:00")
      )
    ) |>
      expect_equal(
        c(
          lubridate::ymd_hms("2021-01-13 00:00:00"),
          lubridate::ymd_hms("2021-01-16 00:00:00")
        )
      )
  }
)

test_that(
  vdoc[["add_spec"]](
    "get_range_date should warn when the list contains a NULL entry",
    c(specs$DATASETS$DATASET_LIST_MOD_DATE_UNAVAILABLE_UI)
  ),
  {
    get_date_range(
      list(
        a = lubridate::ymd_hms("2021-01-13 00:00:00"),
        b = NULL,
        c = lubridate::ymd_hms("2021-01-16 00:00:00")
      )
    ) |>
      expect_warning(
        regexp = "b has no date. no meta attribute or no mtime entry"
      )
  }
)

# Testing add_date_range ----

test_that(
  vdoc[["add_spec"]](
    "add_date_range should add date_range attribute to a dataset based on the dates of the data tables",
    c(specs$DATASETS$DATASET_LIST_MOD_DATE_RANGE)
  ),
  {
    domain_list <- setNames(rep(list(datasets::mtcars), 3), c("a", "b", "c")) |>
      purrr::map2(
        list(
          a = lubridate::ymd_hms("2021-01-13 00:00:00"),
          b = lubridate::ymd_hms("2021-01-14 00:00:00"),
          c = lubridate::ymd_hms("2021-01-16 00:00:00")
        ),
        ~ {
          attr(.x, "meta") <- list(mtime = .y)
          .x
        }
      )

    expected <-
      expect_equal(
        attr(add_date_range(domain_list), "date_range"),
        c(lubridate::ymd_hms("2021-01-13 00:00:00"), lubridate::ymd_hms("2021-01-16 00:00:00"))
      )
  }
)

# Testing format_date_range ----

test_that(
  vdoc[["add_spec"]](
    "format_date_range shows the range, one date when both ends are equal, and 'Date unavailable' otherwise",
    c(specs$DATASETS$DATASET_LIST_MOD_DATE_RANGE)
  ),
  {
    d1 <- lubridate::ymd_hms("2021-01-13 00:00:00")
    d2 <- lubridate::ymd_hms("2021-01-16 00:00:00")

    expect_identical(format_date_range(c(d1, d2)), "2021-Jan-13 (UTC) - 2021-Jan-16 (UTC)")
    expect_identical(format_date_range(c(d1, d1)), "2021-Jan-13 (UTC)")
    expect_identical(format_date_range(as.Date(c(d1, d2))), "2021-Jan-13 (UTC) - 2021-Jan-16 (UTC)")
    # `NULL` is the attribute of a dataset list the app did not prepare
    for (date_range in list(c(NA, NA), c(d1, NA), NULL, d1)) {
      expect_identical(format_date_range(date_range), "Date unavailable")
    }
  }
)

# nolint end
