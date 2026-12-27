# Excel applies number formats only to numeric cells, so numeric metrics must
# be written as numbers rather than text (#2).

export_sample <- function() {
  data <- mdufa::mdufa5 |>
    dplyr::filter(!is.na(.data$metric_type)) |>
    dplyr::group_by(.data$metric_type) |>
    dplyr::slice_head(n = 25) |>
    dplyr::ungroup()
  filepath <- tempfile(fileext = ".xlsx")
  suppressWarnings(export_excel(data, filepath))
  list(data = data, filepath = filepath)
}

test_that("value_formatted stores numeric metrics as numbers", {
  skip_if_not_installed("readxl")
  sample <- export_sample()

  imported <- readxl::read_excel(
    sample$filepath,
    sheet = "data",
    col_types = "list"
  )
  cell_class <- vapply(
    imported$value_formatted,
    function(cell) class(cell)[[1]],
    character(1)
  )
  types <- sample$data$metric_type
  has_value <- !is.na(sample$data$value)

  expect_true(all(cell_class[types != "text" & has_value] == "numeric"))
  expect_true(all(cell_class[types == "text" & has_value] == "character"))
})

test_that("value_formatted strips separators and scales percents", {
  skip_if_not_installed("readxl")
  sample <- export_sample()

  imported <- readxl::read_excel(
    sample$filepath,
    sheet = "data",
    col_types = "list"
  )
  types <- sample$data$metric_type
  value <- sample$data$value
  numbers <- imported$value_formatted

  first_integer <- which(types == "integer" & !is.na(value))[[1]]
  expect_equal(
    numbers[[first_integer]],
    as.numeric(gsub(",", "", value[[first_integer]]))
  )

  first_percent <- which(types == "percent" & !is.na(value))[[1]]
  expect_equal(
    numbers[[first_percent]],
    as.numeric(sub("%", "", value[[first_percent]])) / 100
  )
})

test_that("pivot sheets store numeric metrics as numbers", {
  skip_if_not_installed("readxl")
  sample <- export_sample()

  for (type in c("integer", "double", "percent")) {
    pivot <- readxl::read_excel(sample$filepath, sheet = paste0("pivot_", type))
    # Empty FY columns (future years) are read back as logical
    fy_cols <- names(pivot)[names(pivot) %in% sample$data$fy]
    fy_cols <- fy_cols[!vapply(pivot[fy_cols], \(x) all(is.na(x)), logical(1))]
    expect_gt(length(fy_cols), 0)
    for (col in fy_cols) {
      expect_type(pivot[[col]], "double")
    }
  }
})

test_that("value_as_number handles separators, percents, and text", {
  expect_equal(
    value_as_number(
      c("3,857", "12.5", "95%", "90% Within 180 FDA Days", NA),
      c("integer", "double", "percent", "text", "integer")
    ),
    c(3857, 12.5, 0.95, NA, NA)
  )
})
