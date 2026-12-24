test_that("hier_vignette() does not crash without a browser", {
  # RShowDoc() aborts without a browser
  old_browser <- options(browser = "")
  on.exit(options(old_browser), add = TRUE)

  expect_no_error(res <- hier_vignette())
  expect_type(res, "character")
})
