test_that("a single keyword produces a single query", {
  expect_identical(
    plan_queries("BMW"),
    list(q1 = "BMW")
  )
})


test_that("keywords within query capacity remain in one query", {
  keywords <- c("BMW", "Audi", "Lexus", "Acura", "Ferrari")

  expect_identical(
    plan_queries(keywords),
    list(q1 = keywords)
  )
})


test_that("larger keyword sets are partitioned correctly", {
  keywords <- c(
    "BMW",
    "Audi",
    "Lexus",
    "Acura",
    "Ferrari",
    "Pagani",
    "Koenigsegg",
    "Gumpert Apollo"
  )

  result <- plan_queries(keywords)

  expect_identical(
    result,
    list(
      q1 = c("BMW", "Audi", "Lexus", "Acura", "Ferrari"),
      q2 = c("BMW", "Pagani", "Koenigsegg", "Gumpert Apollo")
    )
  )
})


test_that("explicit anchors are included in every query", {
  keywords <- c(
    "BMW",
    "Audi",
    "Lexus",
    "Acura",
    "Ferrari",
    "Pagani"
  )

  result <- plan_queries(keywords, anchor = "Lexus")

  expect_identical(
    result,
    list(
      q1 = c("Lexus", "BMW", "Audi", "Acura", "Ferrari"),
      q2 = c("Lexus", "Pagani")
    )
  )
})


test_that("keywords and anchors are normalized consistently", {
  keywords <- c(" BMW ", "Audi", "BMW", " Lexus ")

  expect_identical(
    plan_queries(keywords, anchor = " BMW "),
    list(q1 = c("BMW", "Audi", "Lexus"))
  )
})


test_that("invalid keywords are rejected", {
  expect_error(plan_queries(character()), "non-empty")
  expect_error(plan_queries(c("BMW", "")), "non-empty")
  expect_error(plan_queries(c("BMW", " ")), "non-empty")
  expect_error(plan_queries(c("BMW", NA)), "missing")
  expect_error(plan_queries(123), "character vector")
})


test_that("invalid anchors are rejected", {
  keywords <- c("BMW", "Audi")

  expect_error(plan_queries(keywords, anchor = "Lexus"), "anchor")
  expect_error(plan_queries(keywords, anchor = NA), "anchor")
  expect_error(plan_queries(keywords, anchor = 1), "anchor")
  expect_error(plan_queries(keywords, anchor = keywords), "anchor")
})


test_that("invalid query capacities are rejected", {
  keywords <- c("BMW", "Audi")

  for (capacity in list(0, 1, 6, 2.5, NA, Inf, "5", c(2, 5))) {
    expect_error(
      plan_queries(keywords, max_keywords = capacity),
      "max_keywords"
    )
  }
})


test_that("query planning invariants hold across configurations", {
  for (capacity in 2:5) {
    for (n in 1:30) {
      keywords <- paste0("keyword_", seq_len(n))
      anchor <- keywords[1L]

      queries <- plan_queries(
        keywords,
        anchor = anchor,
        max_keywords = capacity
      )

      # All keywords are represented
      expect_setequal(
        unlist(queries, use.names = FALSE),
        keywords
      )

      # No query exceeds the requested capacity
      expect_true(
        all(lengths(queries) <= capacity)
      )

      # Every query contains the anchor
      expect_true(
        all(vapply(
          queries,
          \(x) anchor %in% x,
          logical(1)
        ))
      )

      # No duplicate keywords within a query
      expect_true(
        all(vapply(
          queries,
          \(x) anyDuplicated(x) == 0L,
          logical(1)
        ))
      )

      # Every non-anchor keyword appears exactly once
      non_anchor <- unlist(queries, use.names = FALSE)
      non_anchor <- non_anchor[non_anchor != anchor]

      expect_identical(
        sort(non_anchor),
        sort(setdiff(keywords, anchor))
      )

      # Minimum number of queries under common-anchor design
      expected_n <- max(
        1,
        ceiling((n - 1) / (capacity - 1))
      )

      expect_equal(length(queries), expected_n)

      # Sequential query identifiers
      expect_identical(
        names(queries),
        paste0("q", seq_along(queries))
      )
    }
  }
})
