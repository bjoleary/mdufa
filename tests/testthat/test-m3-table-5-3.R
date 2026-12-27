# MDUFA III Table 5.3 (three-year rolling average) extraction (#21).
# Expected values checked against page 171 of the 2018-12-10 report.

test_that("MDUFA III 2018-12-10 Table 5.3 extracts goal and data rows", {
  skip_if_not_installed("pdftools")
  pdf_path <- find_local_pdf("mdufa-3_2018-12-10")
  skip_if(is.null(pdf_path), "MDUFA III PDF not available locally")

  data <- suppressMessages(suppressWarnings(
    extract_report(pdf_path, mdufa_period = "MDUFA III")
  ))
  table <- data |>
    dplyr::filter(.data$table_number == "5.3") |>
    dplyr::select("performance_metric", "fy", "value") |>
    dplyr::arrange(.data$performance_metric, .data$fy)

  goal <- "Performance Metric"
  decisions <- "Number with a MDUFA decision"
  trimmed <- paste(
    "Number with a MDUFA decision after trimming the upper and lower 5%"
  )
  average <- "Three-year Rolling Average Total Time to MDUFA decision"
  expected <- tibble::tibble(
    performance_metric = rep(c(decisions, trimmed, goal, average), each = 5),
    fy = rep(as.character(2013:2017), times = 4),
    value = c(
      "121", "113", "147", "166", NA,
      "109", "101", "133", "156", NA,
      "3 year cohort 395 days", "3 year cohort 395 days",
      "3 year cohort 390 days", "3 year cohort 390 days",
      "3 year cohort 385 days",
      "316.83", "302.18", "292.48", "263.71", NA
    )
  ) |>
    dplyr::arrange(.data$performance_metric, .data$fy)

  expect_equal(table, expected, ignore_attr = TRUE)
})
