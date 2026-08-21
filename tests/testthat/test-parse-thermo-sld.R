test_that("the bundled legacy SLD parses completely", {
  path <- system.file("extdata", "example-sequence.sld", package = "openSLD")
  result <- parse_thermo_sld(path)

  expect_equal(nrow(result), 363L)
  expect_equal(result$raw_file[c(1L, 363L)], c("Ctrl01", "QC29"))
  expect_equal(result$injOrder, seq_len(363L))
  expect_false(anyNA(result[c(
    "batch", "block", "class", "injOrder", "sampleOrder"
  )]))
})

test_that("multiple JSON records use both boundary paths", {
  headers <- c("batch", "block", "class", "injOrder", "sampleOrder")
  path <- write_sld_strings(c(
    headers,
    json_record_strings(1L),
    json_record_strings(2L)
  ))

  result <- parse_thermo_sld(path)

  expect_equal(result$row, 1:2)
  expect_equal(result$raw_file, c("sample1", "sample2"))
  expect_equal(result$batch, c(101L, 102L))
  expect_equal(result$class, c("Q1C", "Q2C"))
  expect_equal(result$json_offset > 0L, c(TRUE, TRUE))
})

test_that("JSON records with too little context return missing fields", {
  json <- sample_extension_json(row = NULL, raw_file = NULL, label = NULL)
  path <- write_sld_strings(json)

  expect_warning(
    result <- parse_thermo_sld(path),
    "has only 0 surrounding strings"
  )

  expect_true(is.na(result$row))
  expect_true(is.na(result$raw_file))
  expect_true(is.na(result$method_path))
  expect_true(all(is.na(result[openSLD:::.user_field_names])))
})

test_that("malformed and incomplete JSON records are rejected", {
  prefix <- paste0(
    '{"$type":"Thermo.Xcalibur.Common.Models.Experiment.Capabilities.',
    "SampleExtensionInfo"
  )
  malformed <- write_sld_strings(prefix)

  expect_warning(
    expect_error(
      parse_thermo_sld(malformed),
      "No readable Xcalibur SampleExtensionInfo records found"
    ),
    "Could not parse JSON"
  )

  incomplete_json <- jsonlite::toJSON(
    list(
      `$type` = paste0(
        "Thermo.Xcalibur.Common.Models.Experiment.Capabilities.",
        "SampleExtensionInfo"
      ),
      CapabilityData = list()
    ),
    auto_unbox = TRUE
  )
  incomplete <- write_sld_strings(incomplete_json)

  expect_error(
    parse_thermo_sld(incomplete),
    "No readable Xcalibur SampleExtensionInfo records found"
  )
})
