test_that("52-week dates use the exchange's own calendar day", {
  # 2026-12-01 23:00 UTC is 10:00 on Dec 2 in Sydney; 14:30 UTC is 09:30 in New York.
  sydney <- as.numeric(as.POSIXct("2026-12-01 23:00", tz = "UTC"))
  nyc    <- as.numeric(as.POSIXct("2026-12-01 14:30", tz = "UTC"))
  out <- fundManageR:::.tv_session_date(
    as.character(c(sydney, nyc, NA, nyc)),
    c("Australia/Sydney", "America/New_York", "America/New_York", NA)
  )
  expect_equal(out, as.Date(c("2026-12-02", "2026-12-01", NA, NA)))
})

test_that("bond country codes become the lake's country names", {
  expect_equal(
    fundManageR:::.tv_country_name(c("US", "CZ", "HK", "EU", "TR", NA)),
    c("United States", "Czech Republic", "Hong Kong", "Euro Area", "Turkey", NA)
  )
})

test_that("live equity and bond scans fill the repaired columns", {
  skip_on_cran()
  skip_if_offline()
  specs <- fundManageR:::.unified_scanner_specs()
  scan <- function(asset, filter) {
    s <- specs[[asset]]
    raw <- fundManageR:::.scan_tv(s$endpoint, s$cols, filter, c(0L, 2000L))$df
    fundManageR:::.normalize_unified(raw, asset, s$endpoint, Sys.time())
  }
  fill <- function(d, cols) vapply(d[cols], function(x) mean(!is.na(x)), numeric(1))

  us <- scan("equity", list(
    list(left = "exchange", operation = "in_range", right = list("NYSE", "NASDAQ")),
    list(left = "type", operation = "equal", right = "stock")
  ))
  prices <- fill(us, c("price_open", "price_high", "price_low", "amount_change",
                       "date_52w_high", "date_52w_low"))
  expect_true(all(prices > 0.9), info = paste(names(prices), round(prices, 2), collapse = ", "))
  expect_gt(fill(us, "ratio_pe_forward"), 0.2)
  expect_true(all(us$date_52w_high <= Sys.Date() + 1, na.rm = TRUE))

  expect_equal(unname(fill(scan("bond", NULL), "name_country")), 1)

  for (asset in setdiff(names(specs), "equity")) {
    d <- scan(asset, NULL)
    cols <- c("price_open", "price_high", "price_low", if (asset != "coin") "amount_change")
    got <- fill(d, cols)
    expect_true(all(got > 0.9), info = paste(asset, names(got), round(got, 2), collapse = ", "))
  }
})
