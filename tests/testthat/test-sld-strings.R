test_that("UTF-16LE strings are extracted and filtered by length", {
  path <- write_sld_strings(c("A", "BC", "DEF"))

  all <- openSLD:::.extract_utf16_strings(path, min_length = 1L)
  long <- openSLD:::.extract_utf16_strings(path, min_length = 3L)

  expect_equal(all$text, c("A", "BC", "DEF"))
  expect_equal(long$text, "DEF")
  expect_true(all$offset[1] < all$end_offset[1])
})

test_that("an input without printable UTF-16LE strings is empty", {
  path <- tempfile(fileext = ".sld")
  writeBin(as.raw(c(1L, 2L, 3L, 4L)), path)

  result <- openSLD:::.extract_utf16_strings(path)

  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 0L)
  expect_named(result, c("offset", "end_offset", "text"))
})
