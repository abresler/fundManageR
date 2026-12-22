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

# 2026-12-22: accession numbers were stored as the filer-agent prefix in every quarter of the lake.
test_that("13F identifiers survive as text and amounts stay numeric", {
  df <- tibble::tibble(
    ACCESSION_NUMBER = c("0001172661-26-000123", "0001172661-26-000124"),
    FORM13FFILENUMBER = c("028-12345", "028-99999"), SECFILENUMBER = c("801-1", "801-2"),
    CRDNUMBER = c("000165855", NA), SEQUENCENUMBER = c("1", "2"), VALUE = c("52867", "10"))
  out <- fundManageR:::.sec_13f_munge(df, "01sep2026-30nov2026_form13f")
  expect_identical(out$accession_number, df$ACCESSION_NUMBER)
  expect_identical(out[[2]], df$FORM13FFILENUMBER)
  expect_identical(out$secfilenumber, df$SECFILENUMBER)
  expect_identical(out$crdnumber, df$CRDNUMBER)
  expect_equal(as.numeric(out$value), c(52867, 10))
  expect_equal(as.numeric(out$sequencenumber), c(1, 2))
})
