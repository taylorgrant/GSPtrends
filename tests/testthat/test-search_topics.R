test_that("invalid search arguments are rejected", {
  expect_error(search_topics(""), "keyword")
  expect_error(search_topics("   "), "keyword")
  expect_error(search_topics(NA_character_), "keyword")
  expect_error(search_topics(character()), "keyword")
  expect_error(search_topics(c("BMW", "Audi")), "keyword")
  expect_error(search_topics(123), "keyword")

  expect_error(search_topics("BMW", hl = ""), "hl")
  expect_error(search_topics("BMW", hl = NA_character_), "hl")

  expect_error(
    search_topics("BMW", cookie_url = ""),
    "cookie_url"
  )
})


test_that("autocomplete responses are parsed correctly", {
  testthat::local_mocked_bindings(
    get_trends_handle = function(...) NULL
  )

  testthat::local_mocked_bindings(
    curl_fetch_memory = function(...) {
      list(
        status_code = 200L,
        content = charToRaw(
          paste0(
            ")]}'\n",
            '{"default":{"topics":[',
            '{"mid":"/m/0h6dlrc",',
            '"title":"BMW",',
            '"type":"Automobile make"},',
            '{"mid":"/m/03t6fz",',
            '"title":"BMW X5",',
            '"type":"Car model"}',
            ']}}'
          )
        )
      )
    },
    .package = "curl"
  )

  result <- search_topics("BMW")

  expect_s3_class(result, "tbl_df")
  expect_named(result, c("mid", "title", "type"))
  expect_equal(nrow(result), 2L)

  expect_identical(
    result$mid,
    c("/m/0h6dlrc", "/m/03t6fz")
  )

  expect_identical(
    result$title,
    c("BMW", "BMW X5")
  )

  expect_identical(
    result$type,
    c("Automobile make", "Car model")
  )
})


test_that("empty autocomplete responses return a typed tibble", {
  testthat::local_mocked_bindings(
    get_trends_handle = function(...) NULL
  )

  testthat::local_mocked_bindings(
    curl_fetch_memory = function(...) {
      list(
        status_code = 200L,
        content = charToRaw(
          '{"default":{"topics":[]}}'
        )
      )
    },
    .package = "curl"
  )

  result <- search_topics("nonexistent topic")

  expect_equal(nrow(result), 0L)
  expect_named(result, c("mid", "title", "type"))

  expect_type(result$mid, "character")
  expect_type(result$title, "character")
  expect_type(result$type, "character")
})


test_that("HTTP rate limiting produces an informative error", {
  testthat::local_mocked_bindings(
    get_trends_handle = function(...) NULL
  )

  testthat::local_mocked_bindings(
    curl_fetch_memory = function(...) {
      list(
        status_code = 429L,
        content = raw()
      )
    },
    .package = "curl"
  )

  expect_error(
    search_topics("BMW"),
    "HTTP 429"
  )
})


test_that("malformed JSON responses are rejected", {
  testthat::local_mocked_bindings(
    get_trends_handle = function(...) NULL
  )

  testthat::local_mocked_bindings(
    curl_fetch_memory = function(...) {
      list(
        status_code = 200L,
        content = charToRaw("Invalid JSON")
      )
    },
    .package = "curl"
  )

  expect_error(
    search_topics("BMW"),
    "invalid JSON response"
  )
})


test_that("unexpected response structures are rejected", {
  testthat::local_mocked_bindings(
    get_trends_handle = function(...) NULL
  )

  testthat::local_mocked_bindings(
    curl_fetch_memory = function(...) {
      list(
        status_code = 200L,
        content = charToRaw(
          '{"unexpected":[]}'
        )
      )
    },
    .package = "curl"
  )

  expect_error(
    search_topics("BMW"),
    "unexpected.*response structure",
    ignore.case = TRUE
  )
})
