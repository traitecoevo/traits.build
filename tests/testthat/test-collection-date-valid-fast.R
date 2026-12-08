# `util_collection_date_is_valid()` checks all values at once. It must agree
# with the value-by-value check it replaced, kept here as the reference.
reference_bounds <- function(value) {
  if (!grepl("^[0-9]{4}(-[0-9]{2}(-[0-9]{2})?)?$", value)) return(NULL)
  precision <- nchar(value)
  first <- as.Date(
    switch(as.character(precision), "4" = paste0(value, "-01-01"), "7" = paste0(value, "-01"), value),
    format = "%Y-%m-%d"
  )
  if (is.na(first) || first < as.Date("1700-01-01") || first > Sys.Date()) return(NULL)
  last <- switch(
    as.character(precision),
    "4" = as.Date(paste0(value, "-12-31")),
    "7" = seq(first, by = "month", length.out = 2)[2] - 1,
    first
  )
  c(first, last)
}

reference_is_valid_one <- function(value) {
  n_separators <- nchar(gsub("[^/]", "", value))
  parts <- strsplit(value, "/", fixed = TRUE)[[1]]
  if (n_separators > 1 || length(parts) != n_separators + 1) return(FALSE)
  bounds <- lapply(parts, reference_bounds)
  if (any(vapply(bounds, is.null, logical(1)))) return(FALSE)
  length(bounds) == 1 || bounds[[1]][1] <= bounds[[2]][2]
}

reference_is_valid <- function(x) {
  x <- as.character(x)
  values <- unique(x[!is.na(x)])
  valid <- vapply(values, reference_is_valid_one, logical(1), USE.NAMES = FALSE)
  valid[match(x, values)]
}

test_that("all-at-once date check agrees with the value-by-value one", {
  set.seed(4)
  today <- Sys.Date()
  years <- c("1600", "1699", "1700", "1701", "1899", "1900", "2000", "2020", "2024", format(today, "%Y"),
             format(today + 400, "%Y"), "9999", "0000", "20", "20201")
  months <- c("00", "01", "02", "09", "10", "11", "12", "13", "1", "")
  days <- c("00", "01", "28", "29", "30", "31", "32", "1", "")
  one <- function() {
    y <- sample(years, 1); m <- sample(months, 1); d <- sample(days, 1)
    switch(sample(4, 1), y, paste0(y, "-", m), paste0(y, "-", m, "-", d), format(today + sample(-3:3, 1)))
  }
  junk <- c("", "/", "//", "2020/", "/2020", "2020//2021", "2020/2021/2022", " 2020", "2020 ", "2020-02-29T10:00",
            "unknown/2020", ".na/2020", "2020-2021", "abcd", "2020-ab", "2019/2020", "2020/2019", "2020-03/2020-02",
            "2020-02/2020-02-29", "2020-02-29/2020-02", "1900-02-29", "2000-02-29", NA)
  x <- c(junk, replicate(4000, if (runif(1) < 0.3) paste0(one(), "/", one()) else one()))
  expect_identical(util_collection_date_is_valid(x), reference_is_valid(x))
  expect_identical(util_collection_date_is_valid(character(0)), reference_is_valid(character(0)))
  expect_identical(util_collection_date_is_valid(c(NA, NA)), reference_is_valid(c(NA, NA)))
  # Every day of a leap and a common year, at each precision
  days_all <- format(seq(as.Date("1999-12-01"), as.Date("2001-01-31"), by = "day"))
  months_all <- unique(substr(days_all, 1, 7))
  ranges <- paste0(sample(c(days_all, months_all), 2000, TRUE), "/", sample(c(days_all, months_all, "1999", "2000"), 2000, TRUE))
  expect_identical(util_collection_date_is_valid(c(days_all, months_all, ranges)),
                   reference_is_valid(c(days_all, months_all, ranges)))
})
