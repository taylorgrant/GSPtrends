build_constraints <- function(data) {
  pairs <- combn(unique(data$query), 2, simplify = FALSE)
  map_dfr(pairs, function(p) {
    x <- data |>
      filter(query == p[1], hits_status == 'observed', hits >= 1) |>
      select(date, keyword, x = hits)
    y <- data |>
      filter(query == p[2], hits_status == 'observed', hits >= 1) |>
      select(date, keyword, y = hits)
    inner_join(x, y, by = c('date', 'keyword'), relationship = 'one-to-one') |>
      group_by(keyword) |>
      summarise(
        n = n(),
        lower_bound = max((x - .5) / (y + .5)),
        upper_bound = min((x + .5) / (y - .5)),
        .groups = 'drop'
      ) |>
      mutate(
        reference = p[1],
        target = p[2],
        feasible = lower_bound <= upper_bound,
        .before = 1
      )
  })
}
