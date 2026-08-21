test_that("the null fallback operator handles both cases", {
  expect_equal(openSLD:::`%||%`(NULL, "fallback"), "fallback")
  expect_equal(openSLD:::`%||%`(character(), "fallback"), "fallback")
  expect_equal(openSLD:::`%||%`("value", "fallback"), "value")
})

test_that("user fields are detected independently and converted", {
  complete <- make_string_table(c(
    "batch", "block", "class", "injOrder", "sampleOrder",
    "1", "2", "QC", "3", '4"', "C:\\method"
  ))
  fields <- openSLD:::.user_fields_at_method(complete, 11L)

  expect_equal(
    unname(fields),
    c("1", "2", "QC", "3", "4")
  )

  partial <- make_string_table(c(
    "class", "batch", "unused", "QC", "2", "C:\\method"
  ))
  fields <- openSLD:::.user_fields_at_method(partial, 6L)
  expect_equal(unname(fields[c("batch", "class")]), c("2", "QC"))
  expect_true(all(is.na(fields[c("block", "injOrder", "sampleOrder")])))

  absent <- make_string_table(c("sample", "C:\\method"))
  expect_true(all(is.na(openSLD:::.user_fields_at_method(absent, 2L))))
  expect_true(all(is.na(openSLD:::.user_fields_at_method(complete, NA_integer_))))

  converted <- openSLD:::.convert_user_fields(data.frame(
    batch = "1", block = "2", class = "QC", injOrder = "3",
    sampleOrder = "4"
  ))
  expect_type(converted$batch, "integer")
  expect_type(converted$class, "character")
})

test_that("legacy records parse with full or missing metadata", {
  strings <- make_string_table(c(
    "batch", "block", "class", "injOrder", "sampleOrder",
    "RA1", "sample", "1", "2", "QC", "3", '4"',
    "C:\\method", "sample.", "C:\\data", "RA1"
  ))
  result <- openSLD:::.parse_legacy_sld(strings)

  expect_equal(result$row, 1L)
  expect_equal(result$raw_file, "sample")
  expect_equal(result$rack, "RA1")
  expect_equal(result$batch, 1L)
  expect_equal(result$sampleOrder, 4L)

  without_fields <- make_string_table(c(
    "sample", "C:\\method", "sample.", "C:\\data"
  ))
  result <- openSLD:::.parse_legacy_sld(without_fields)
  expect_equal(result$raw_file, "sample")
  expect_true(is.na(result$rack))
  expect_true(all(is.na(result[openSLD:::.user_field_names])))
})

test_that("legacy parsing reports an unsupported layout", {
  strings <- make_string_table(c("not", "an", "SLD", "record"))
  expect_error(
    openSLD:::.parse_legacy_sld(strings),
    "No supported Xcalibur sequence records found"
  )
})
