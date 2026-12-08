test_that("align_dates_seasonal handles different input types correctly", {
  # Test date vector input
  dates <- seq(as.Date("2020-01-01"), as.Date("2024-03-01"), by = "week")
  expect_s3_class(
    align_dates_seasonal(dates, date_resolution = "week"),
    "data.frame"
  )

  # Test data.frame input with quoted column name
  df <- data.frame(date = dates)
  expect_s3_class(
    align_dates_seasonal(df, dates_from = "date", date_resolution = "week"),
    "data.frame"
  )

  # Test data.frame input with unquoted column name
  expect_s3_class(
    align_dates_seasonal(df, dates_from = date, date_resolution = "week"),
    "data.frame"
  )
})

test_that("align_dates_seasonal handles different date formats", {
  # Create test data with different date formats
  dates_df <- data.frame(
    iso_date = "2024-03-09",
    month = "2024-03",
    week = "2024-W10",
    week_day = "2024-W10-1"
  )

  # Test each format
  expect_no_error(align_dates_seasonal(dates_df, dates_from = iso_date))
  expect_no_error(align_dates_seasonal(dates_df, dates_from = month))
  expect_no_error(align_dates_seasonal(dates_df, dates_from = week))
  expect_no_error(align_dates_seasonal(dates_df, dates_from = week_day))
})

test_that("align_dates_seasonal handles different date resolutions", {
  dates <- seq(as.Date("2020-01-01"), as.Date("2024-03-01"), by = "day")
  df <- data.frame(date = dates)

  # Test each resolution
  expect_no_error(align_dates_seasonal(df, dates_from = date, date_resolution = "week"))
  expect_no_error(align_dates_seasonal(df, dates_from = date, date_resolution = "isoweek"))
  expect_no_error(align_dates_seasonal(df, dates_from = date, date_resolution = "epiweek"))
  expect_no_error(align_dates_seasonal(df, dates_from = date, date_resolution = "month"))
  expect_no_error(align_dates_seasonal(df, dates_from = date, date_resolution = "day"))
})

test_that("align_dates_seasonal correctly identifies current season", {
  dates <- seq(as.Date("2020-01-01"), as.Date("2024-03-01"), by = "week")
  result <- align_dates_seasonal(dates, date_resolution = "week")

  # Check that the most recent season is marked as current
  expect_true(result$current_season[which.max(result$date)])
})

test_that("align_dates_seasonal handles leap weeks correctly", {
  # Create data that includes week 53
  dates <- seq(as.Date("2020-01-01"), as.Date("2024-03-01"), by = "week")

  # Test with drop_leap_week = TRUE
  result_drop <- align_dates_seasonal(
    dates,
    date_resolution = "week",
    drop_leap_week = TRUE
  )
  expect_false(any(result_drop$week == "53" & !result_drop$current_season))

  # Test with drop_leap_week = FALSE
  result_keep <- align_dates_seasonal(
    dates,
    date_resolution = "week",
    drop_leap_week = FALSE
  )
  expect_true(any(result_keep$week == "53"))
})

test_that("align_dates_seasonal handles custom start points", {
  dates <- seq(as.Date("2020-01-01"), as.Date("2024-03-01"), by = "week")

  # Test custom starts for different resolutions
  expect_no_error(
    align_dates_seasonal(dates, date_resolution = "week", start = 40)
  )
  expect_no_error(
    align_dates_seasonal(dates, date_resolution = "month", start = 9)
  )
  expect_no_error(
    align_dates_seasonal(dates, date_resolution = "day", start = 200)
  )
})

test_that("align_dates_seasonal handles custom target years", {
  dates <- seq(as.Date("2020-01-01"), as.Date("2024-03-01"), by = "week")

  expect_no_error(result <- align_dates_seasonal(
    dates,
    date_resolution = "week",
    target_year = 2020
  ))

  # Check that aligned dates are in target year or target year + 1
  expect_true(all(
    lubridate::year(result$date_aligned) %in% c(2020, 2021)
  ))
})

test_that("align_dates_seasonal aligns day resolution by season", {
  # Seasons 2022/23 and 2023/24 with the default start = 150 (end of May)
  dates <- as.Date(c(
    "2022-08-01", "2023-02-01",
    "2023-06-15", "2023-12-15", "2024-01-15", "2024-03-01"
  ))

  # Default target year keeps the most recent season unchanged
  result <- align_dates_seasonal(dates, date_resolution = "day")
  expect_identical(
    result$date_aligned,
    as.Date(c(
      "2023-08-01", "2024-02-01",
      "2023-06-15", "2023-12-15", "2024-01-15", "2024-03-01"
    ))
  )
  expect_identical(result$season, rep(c("2022/23", "2023/24"), times = c(2, 4)))
  # Dates within a season stay in chronological order after alignment
  expect_false(is.unsorted(result$date_aligned[result$season == "2023/24"]))

  # Explicit target year: season start in target_year, season end in target_year + 1
  result <- align_dates_seasonal(dates, date_resolution = "day", target_year = 2020)
  expect_identical(
    result$date_aligned,
    as.Date(c(
      "2020-08-01", "2021-02-01",
      "2020-06-15", "2020-12-15", "2021-01-15", "2021-03-01"
    ))
  )

  # start = 1 aligns calendar years, i.e. everything into the target year
  result <- align_dates_seasonal(dates, date_resolution = "day", start = 1)
  expect_identical(
    result$date_aligned,
    as.Date(c(
      "2024-08-01", "2024-02-01",
      "2024-06-15", "2024-12-15", "2024-01-15", "2024-03-01"
    ))
  )
})

test_that("align_dates_seasonal pads the second year of the season label", {
  # Seasons 1999/00 and 2005/06 for all default start points
  dates <- as.Date(c("1999-10-04", "2000-02-07", "2005-10-03", "2006-01-09"))

  for (date_res in c("week", "epiweek", "month", "day")) {
    result <- align_dates_seasonal(dates, date_resolution = date_res)
    expect_identical(result$season, rep(c("1999/00", "2005/06"), each = 2), label = date_res)
  }
})

test_that("align_dates_seasonal handles missing dates", {
  # Seasons 2022/23 and 2023/24 for all default start points, plus one missing date
  dates <- as.Date(c("2022-10-03", "2023-10-02", "2024-01-08", NA))

  for (date_res in c("week", "epiweek", "month", "day")) {
    expect_no_warning(result <- align_dates_seasonal(dates, date_resolution = date_res))

    # NA rows are kept, have no season and don't affect the current season
    expect_identical(nrow(result), 4L, label = date_res)
    expect_identical(result$season, c("2022/23", "2023/24", "2023/24", NA), label = date_res)
    expect_identical(result$current_season, c(FALSE, TRUE, TRUE, NA), label = date_res)
    expect_true(is.na(result$date_aligned[4]), label = date_res)
  }
})

test_that("align_dates_seasonal keeps epiweek 53 and epiweek 1 apart", {
  # Epiyear 2025 has an epiweek 53, but ISO year 2025 has no week 53
  df <- data.frame(date = as.Date(c("2025-12-21", "2025-12-28", "2026-01-04", "2026-01-11")))
  result <- align_dates_seasonal(df, date, date_resolution = "epiweek")

  # Consecutive epiweeks stay one week apart
  expect_equal(as.numeric(diff(result$date_aligned)), c(7, 7, 7))
})

test_that("align_dates_seasonal errors on invalid inputs", {
  dates <- seq(as.Date("2020-01-01"), as.Date("2024-03-01"), by = "week")

  # Test invalid date resolution
  expect_error(
    align_dates_seasonal(dates, date_resolution = "invalid")
  )

  # Test invalid date format
  invalid_dates <- data.frame(date = c("invalid", "dates"))
  expect_error(
    align_dates_seasonal(invalid_dates, dates_from = date)
  )
})

test_that("align_dates_seasonal errors on invalid inputs", {
  dates <- seq(as.Date("2020-01-01"), as.Date("2024-03-01"), by = "week")

  # Test invalid date resolution
  expect_error(
    align_dates_seasonal(dates, date_resolution = "invalid")
  )

  # Test invalid date format
  invalid_dates <- data.frame(date = c("invalid", "dates"))
  expect_error(
    align_dates_seasonal(invalid_dates, dates_from = date)
  )
})
