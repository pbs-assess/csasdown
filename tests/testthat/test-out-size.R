test_that("numeric out.width that looks like inches warns once", {
  output <- resdoc_docx()
  hook <- output$knitr$opts_hooks$out.width

  expect_warning(hook(list(out.width = 6.5)), "pixels")
  expect_no_warning(hook(list(out.width = 6.5)))
})

test_that("out.width with units or large pixel values does not warn", {
  output <- resdoc_docx()
  hook <- output$knitr$opts_hooks$out.width

  expect_no_warning(hook(list(out.width = "6.5in")))
  expect_no_warning(hook(list(out.width = "80%")))
  expect_no_warning(hook(list(out.width = 400)))
})

test_that("numeric out.height that looks like inches warns", {
  output <- resdoc_docx()
  expect_warning(
    output$knitr$opts_hooks$out.height(list(out.height = 4)),
    "pixels"
  )
})
