# 2026-09: the SEC moved new 13F files to another folder; the hardcoded one returned 404 for three months.
test_that("13F addresses come from the listing, whichever folder the SEC uses", {
  body <- paste0(
    '<a href="/files/datastandardsinnovation/data/form-13f-data-sets/01sep2026-30nov2026_form13f.zip">a</a>',
    '<a href="/files/structureddata/data/form-13f-data-sets/01mar2026-31may2026_form13f.zip">b</a>',
    '<a href="/files/structureddata/data/form-13f-data-sets/01mar2026-31may2026_form13f.zip">b again</a>',
    '<a href="/files/structureddata/data/form-13f-data-sets/2023q4_form13f.zip">old style</a>')
  out <- fundManageR:::.sec_13f_parse_listing(body)
  expect_equal(out$period, c("01sep2026-30nov2026_form13f", "01mar2026-31may2026_form13f"))
  expect_equal(out$url, paste0("https://www.sec.gov/files/",
    c("datastandardsinnovation", "structureddata"), "/data/form-13f-data-sets/", out$period, ".zip"))
})

test_that("a listing without 13F files is an error, not an empty result", {
  expect_error(fundManageR:::.sec_13f_parse_listing("<html></html>"), "No 13F period")
})
