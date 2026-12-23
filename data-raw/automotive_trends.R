# Prepare bundled automotive search interest data.

trends <- readRDS("data-raw/readme_trends.rds")

automotive_trends <- trends$data

usethis::use_data(
  automotive_trends,
  overwrite = TRUE,
  compress = "xz"
)
