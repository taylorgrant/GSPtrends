test_that("single search terms are extracted correctly", {
  result <- extract_trends_queries(
    "https://trends.google.com/trends/explore?q=BMW"
  )

  expect_identical(result$query, "BMW")
  expect_identical(result$query_type, "term")
})


test_that("multiple search terms preserve their ordering", {
  result <- extract_trends_queries(
    paste0(
      "https://trends.google.com/trends/explore",
      "?date=today%205-y&geo=US&q=BMW,Audi,Lexus"
    )
  )

  expect_identical(
    result$query,
    c("BMW", "Audi", "Lexus")
  )

  expect_identical(
    result$query_type,
    rep("term", 3)
  )
})


test_that("topic identifiers are classified correctly", {
  result <- extract_trends_queries(
    paste0(
      "https://trends.google.com/trends/explore",
      "?q=%2Fm%2F0h6dlrc,%2Fg%2F12345,BMW"
    )
  )

  expect_identical(
    result$query,
    c("/m/0h6dlrc", "/g/12345", "BMW")
  )

  expect_identical(
    result$query_type,
    c("topic", "topic", "term")
  )
})


test_that("URL-encoded search terms are decoded correctly", {
  result <- extract_trends_queries(
    paste0(
      "https://trends.google.com/trends/explore",
      "?q=Gumpert%20Apollo,Mercedes+Benz,C%2B%2B"
    )
  )

  expect_identical(
    result$query,
    c("Gumpert Apollo", "Mercedes Benz", "C++")
  )
})


test_that("encoded literal commas are preserved", {
  result <- extract_trends_queries(
    paste0(
      "https://trends.google.com/trends/explore",
      "?q=hello%2Cworld,BMW"
    )
  )

  expect_identical(
    result$query,
    c("hello,world", "BMW")
  )
})


test_that("duplicate search terms are preserved", {
  result <- extract_trends_queries(
    "https://trends.google.com/trends/explore?q=BMW,Audi,BMW"
  )

  expect_identical(
    result$query,
    c("BMW", "Audi", "BMW")
  )
})


test_that("missing query parameters are rejected", {
  expect_error(
    extract_trends_queries(
      "https://trends.google.com/trends/explore?geo=US"
    ),
    "No query parameter"
  )

  expect_error(
    extract_trends_queries(
      "https://trends.google.com/trends/explore?q="
    ),
    "No query parameter"
  )
})


test_that("empty query values are rejected", {
  base_url <- paste0(
    "https://trends.google.com/trends/explore?q="
  )

  for (query in c(",BMW", "BMW,", "BMW,,Audi", "BMW,%20")) {
    expect_error(
      extract_trends_queries(
        paste0(base_url, query)
      ),
      "empty values"
    )
  }
})


test_that("invalid URL arguments are rejected", {
  expect_error(
    extract_trends_queries(NULL),
    "non-empty character string"
  )

  expect_error(
    extract_trends_queries(NA_character_),
    "non-empty character string"
  )

  expect_error(
    extract_trends_queries(""),
    "non-empty character string"
  )

  expect_error(
    extract_trends_queries(c("url1", "url2")),
    "non-empty character string"
  )
})
