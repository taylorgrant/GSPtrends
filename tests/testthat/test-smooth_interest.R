make_smooth_data <- function() {
  tibble::tibble(
    date = seq(
      as.Date("2024-01-01"),
      by = "week",
      length.out = 5
    ),
    keyword = "BMW",
    hits_calibrated = c(10, 20, 30, 40, 50)
  )
}

test_that("trailing moving averages are calculated correctly", {
  result <- smooth_interest(
    make_smooth_data(),
    window = 3
  )

  expect_equal(
    result$hits_smoothed,
    c(NA, NA, 20, 30, 40)
  )
})


test_that("centered moving averages are calculated correctly", {
  result <- smooth_interest(
    make_smooth_data(),
    window = 3,
    align = "center"
  )

  expect_equal(
    result$hits_smoothed,
    c(NA, 20, 30, 40, NA)
  )
})


test_that("leading moving averages are calculated correctly", {
  result <- smooth_interest(
    make_smooth_data(),
    window = 3,
    align = "left"
  )

  expect_equal(
    result$hits_smoothed,
    c(20, 30, 40, NA, NA)
  )
})


test_that("even centered windows include an additional future observation", {
  result <- smooth_interest(
    make_smooth_data(),
    window = 4,
    align = "center"
  )

  expect_equal(
    result$hits_smoothed,
    c(NA, 25, 35, NA, NA)
  )
})


test_that("incomplete boundary windows can be retained", {
  result <- smooth_interest(
    make_smooth_data(),
    window = 3,
    complete = FALSE
  )

  expect_equal(
    result$hits_smoothed,
    c(10, 15, 20, 30, 40)
  )
})


test_that("window length one preserves original values", {
  data <- make_smooth_data()

  for (align in c("right", "center", "left")) {
    result <- smooth_interest(
      data,
      window = 1,
      align = align
    )

    expect_equal(
      result$hits_smoothed,
      data$hits_calibrated
    )
  }
})


test_that("windows longer than the series are supported", {
  data <- make_smooth_data()

  result <- smooth_interest(
    data,
    window = 10
  )

  expect_true(all(is.na(result$hits_smoothed)))

  partial <- smooth_interest(
    data,
    window = 10,
    complete = FALSE
  )

  expect_equal(
    partial$hits_smoothed,
    c(10, 15, 20, 25, 30)
  )
})

test_that("missing values invalidate windows by default", {
  data <- make_smooth_data()
  data$hits_calibrated[2] <- NA_real_

  result <- smooth_interest(
    data,
    window = 3
  )

  expect_equal(
    result$hits_smoothed,
    c(NA, NA, NA, NA, 40)
  )
})


test_that("missing values can be excluded from moving averages", {
  data <- make_smooth_data()
  data$hits_calibrated[2] <- NA_real_

  result <- smooth_interest(
    data,
    window = 3,
    na.rm = TRUE
  )

  expect_equal(
    result$hits_smoothed,
    c(NA, NA, 20, 35, 40)
  )
})


test_that("all-missing windows return NA rather than NaN", {
  data <- make_smooth_data()
  data$hits_calibrated[] <- NA_real_

  result <- smooth_interest(
    data,
    window = 3,
    na.rm = TRUE,
    complete = FALSE
  )

  expect_true(all(is.na(result$hits_smoothed)))
  expect_false(any(is.nan(result$hits_smoothed)))
})


test_that("complete windows refer to positions rather than valid values", {
  data <- make_smooth_data()
  data$hits_calibrated[1:2] <- NA_real_

  result <- smooth_interest(
    data,
    window = 3,
    complete = TRUE,
    na.rm = TRUE
  )

  expect_equal(
    result$hits_smoothed,
    c(NA, NA, 30, 35, 40)
  )
})

test_that("moving averages are calculated independently by keyword", {
  bmw <- make_smooth_data()

  audi <- bmw |>
    dplyr::mutate(
      keyword = "Audi",
      hits_calibrated = hits_calibrated * 2
    )

  data <- dplyr::bind_rows(bmw, audi)

  result <- smooth_interest(data, window = 3)

  expect_equal(
    result$hits_smoothed[result$keyword == "BMW"],
    c(NA, NA, 20, 30, 40)
  )

  expect_equal(
    result$hits_smoothed[result$keyword == "Audi"],
    c(NA, NA, 40, 60, 80)
  )
})


test_that("irregular timestamp grids generate a warning", {
  data <- make_smooth_data()[-3, ]

  expect_warning(
    result <- smooth_interest(data, window = 3),
    "Timestamps are irregular"
  )

  expect_equal(
    result$hits_smoothed,
    c(NA, NA, 70 / 3, 110 / 3)
  )
})


test_that("internal keyword gaps generate a warning on regular union grids", {
  bmw <- make_smooth_data()

  audi <- bmw[-3, ] |>
    dplyr::mutate(keyword = "Audi")

  data <- dplyr::bind_rows(bmw, audi)

  expect_true(infer_frequency(data)$regular)

  expect_warning(
    result <- smooth_interest(data, window = 3),
    "Timestamps are irregular"
  )

  expect_equal(nrow(result), nrow(data))
})


test_that("different series boundaries do not imply irregular spacing", {
  bmw <- make_smooth_data()

  audi <- bmw[-1, ] |>
    dplyr::mutate(keyword = "Audi")

  data <- dplyr::bind_rows(bmw, audi)

  expect_no_warning(
    smooth_interest(data, window = 3)
  )
})


test_that("monthly observations are evaluated using calendar intervals", {
  data <- tibble::tibble(
    date = seq(
      as.Date("2024-01-01"),
      by = "month",
      length.out = 12
    ),
    keyword = "BMW",
    hits_calibrated = seq_len(12)
  )

  expect_no_warning(
    result <- smooth_interest(data, window = 3)
  )

  expect_equal(
    result$hits_smoothed,
    c(NA, NA, 2:11)
  )
})


test_that("missing months within individual keyword series are detected", {
  bmw <- tibble::tibble(
    date = seq(
      as.Date("2024-01-01"),
      by = "month",
      length.out = 12
    ),
    keyword = "BMW",
    hits_calibrated = seq_len(12)
  )

  audi <- bmw[-5, ] |>
    dplyr::mutate(keyword = "Audi")

  expect_warning(
    smooth_interest(
      dplyr::bind_rows(bmw, audi),
      window = 3
    ),
    "Timestamps are irregular"
  )
})

test_that("alternative numeric columns can be smoothed", {
  data <- make_smooth_data() |>
    dplyr::mutate(alternative = hits_calibrated * 2)

  result <- smooth_interest(
    data,
    value = "alternative",
    window = 3
  )

  expect_equal(
    result$hits_smoothed,
    c(NA, NA, 40, 60, 80)
  )

  expect_true(
    all(result$smoothing_value == "alternative")
  )
})


test_that("smoothing metadata is recorded correctly", {
  result <- smooth_interest(
    make_smooth_data(),
    window = 3,
    align = "center"
  )

  expect_identical(
    unique(result$smoothing_window),
    3L
  )

  expect_identical(
    unique(result$smoothing_alignment),
    "center"
  )

  expect_identical(
    unique(result$smoothing_value),
    "hits_calibrated"
  )
})


test_that("transformation metadata is preserved during smoothing", {
  data <- transform_interest(
    make_smooth_data(),
    method = "index"
  )

  result <- smooth_interest(
    data,
    value = "hits_transformed",
    window = 3
  )

  expect_identical(result[names(data)], data)

  expect_equal(
    result$hits_smoothed,
    c(NA, NA, 200 / 3, 100, 400 / 3)
  )
})


test_that("existing smoothing columns can be recalculated", {
  data <- make_smooth_data()

  first <- smooth_interest(data, window = 3)

  second <- smooth_interest(first, window = 2)

  expected <- smooth_interest(data, window = 2)

  expect_equal(second, expected)
})


test_that("input ordering and grouping do not affect results", {
  data <- make_smooth_data()

  reversed <- data[rev(seq_len(nrow(data))), ] |>
    dplyr::group_by(date)

  expect_equal(
    smooth_interest(reversed, window = 3),
    smooth_interest(data, window = 3)
  )
})


test_that("argument names are not masked by data columns", {
  data <- make_smooth_data() |>
    dplyr::mutate(
      window = 100L,
      align = "left",
      before = 0L,
      after = 0L,
      complete = FALSE,
      value = "keyword"
    )

  result <- smooth_interest(
    data,
    window = 3,
    align = "right",
    complete = TRUE
  )

  expect_equal(
    result$hits_smoothed,
    c(NA, NA, 20, 30, 40)
  )

  expect_true(all(result$smoothing_window == 3L))
  expect_true(all(result$smoothing_alignment == "right"))
})

test_that("single-observation series are supported", {
  data <- make_smooth_data()[1, ]

  result <- smooth_interest(
    data,
    window = 3
  )

  expect_true(is.na(result$hits_smoothed))

  partial <- smooth_interest(
    data,
    window = 3,
    complete = FALSE
  )

  expect_equal(partial$hits_smoothed, 10)
})


test_that("empty datasets return empty smoothing columns", {
  data <- make_smooth_data()[0, ]

  expect_no_warning(
    result <- smooth_interest(data)
  )

  expect_equal(nrow(result), 0)
  expect_type(result$hits_smoothed, "double")
  expect_type(result$smoothing_window, "integer")
  expect_type(result$smoothing_alignment, "character")
  expect_type(result$smoothing_value, "character")
})


test_that("invalid window lengths are rejected", {
  data <- make_smooth_data()

  for (window in list(
    0,
    -1,
    1.5,
    Inf,
    NA_real_,
    c(1, 2),
    "3",
    .Machine$integer.max + 1
  )) {
    expect_error(
      smooth_interest(data, window = window),
      "positive integer"
    )
  }
})


test_that("invalid logical arguments are rejected", {
  data <- make_smooth_data()

  for (x in list(NA, 1, "TRUE", c(TRUE, FALSE))) {
    expect_error(
      smooth_interest(data, complete = x),
      "complete must be TRUE or FALSE"
    )

    expect_error(
      smooth_interest(data, na.rm = x),
      "na.rm must be TRUE or FALSE"
    )
  }
})


test_that("duplicate observations are rejected", {
  data <- make_smooth_data()

  expect_error(
    smooth_interest(dplyr::bind_rows(data, data[1, ])),
    "one observation per keyword per date"
  )
})


test_that("invalid dates and keywords are rejected", {
  data <- make_smooth_data()
  data$date[1] <- NA

  expect_error(
    smooth_interest(data),
    "valid and non-missing"
  )

  data <- make_smooth_data()
  data$keyword[1] <- NA_character_

  expect_error(
    smooth_interest(data),
    "valid and non-missing"
  )

  data <- make_smooth_data()
  data$date <- as.character(data$date)

  expect_error(
    smooth_interest(data),
    "Date or POSIXct"
  )
})


test_that("invalid value columns are rejected", {
  data <- make_smooth_data()

  expect_error(
    smooth_interest(data, value = "missing"),
    "Missing required columns"
  )

  expect_error(
    smooth_interest(data, value = "keyword"),
    "must be numeric"
  )

  expect_error(
    smooth_interest(data, value = c("x", "y")),
    "non-empty column name"
  )

  data$hits_calibrated[1] <- Inf

  expect_error(
    smooth_interest(data),
    "cannot contain infinite values"
  )
})
