test_that("key_range_date returns one range per label and level", {
  breaks <- as.Date(c("2023-11-01", "2023-12-01", "2024-01-01", "2024-02-01"))
  scale <- scale_x_date(breaks = breaks, date_labels = "%b %Y")
  scale$train(as.numeric(range(breaks)))
  key <- key_range_date()(scale, "x")
  years <- key[key$.level == 1, ]

  expect_s3_class(key, "key_range")
  expect_equal(key$.level, c(0, 0, 0, 0, 1, 1))
  expect_equal(years$.label, c("2023", "2024"))
  # Without padding, each year runs from its first to its last break
  expect_equal(years$start, as.Date(c("2023-11-01", "2024-01-01")))
  expect_equal(years$end, as.Date(c("2023-12-01", "2024-02-01")))
})

test_that("key_range_date works with datetime scales", {
  breaks <- as.POSIXct(c("2024-02-04 18:00", "2024-02-05 00:00", "2024-02-05 06:00"), tz = "GMT")
  scale <- scale_x_datetime(breaks = breaks, date_labels = "%Hh %d %b")
  scale$train(as.numeric(range(breaks)))
  key <- key_range_date()(scale, "x")
  days <- key[key$.level == 1, ]

  expect_s3_class(key$start, "POSIXct")
  expect_equal(days$.label, c("04", "05"))
  expect_equal(as.numeric(days$start), as.numeric(breaks[1:2]))
  expect_equal(as.numeric(days$end), as.numeric(breaks[c(1, 3)]))
})

test_that("key_range_date pads each range by its own gap", {
  # Irregular breaks: 45 days between 2023 and 2024, 62 days between 2024 and 2025
  breaks <- as.Date(c("2023-11-01", "2023-12-01", "2024-01-15", "2024-12-01", "2025-02-01"))
  scale <- scale_x_date(breaks = breaks, date_labels = "%b %Y")
  scale$train(as.numeric(range(breaks)))
  key <- key_range_date(pad_date = 0.5)(scale, "x")
  years <- key[key$.level == 1, ]

  # Neighbouring years meet in the middle of the gap between them
  expect_equal(years$end[1:2], years$start[2:3])
  expect_equal(years$end[2], as.Date("2025-01-01"))
})

test_that("guide_axis_nested_date draws all types", {
  p <- ggplot(data.frame(date = as.Date("2023-11-01") + 0:120), aes(x = date)) +
    geom_epicurve(date_resolution = "week")

  for (type in c("bracket", "fence", "box")) {
    expect_no_error(ggplotGrob(
      p + scale_x_date(date_breaks = "1 month", date_labels = "%b %Y", guide = guide_axis_nested_date(type = type))
    ))
  }
})
