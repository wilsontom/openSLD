make_string_table <- function(text) {
  data.frame(
    offset = seq_along(text),
    end_offset = seq_along(text),
    text = text,
    stringsAsFactors = FALSE
  )
}

write_sld_strings <- function(text, path = tempfile(fileext = ".sld")) {
  encode <- function(value) {
    as.vector(rbind(as.integer(charToRaw(value)), 0L))
  }

  bytes <- unlist(lapply(text, function(value) {
    c(encode(value), 1L, 1L)
  }), use.names = FALSE)

  writeBin(as.raw(bytes), path)
  path
}

sample_extension_json <- function(row = 1L, raw_file = "sample", label = 1L) {
  jsonlite::toJSON(
    list(
      `$type` = paste0(
        "Thermo.Xcalibur.Common.Models.Experiment.Capabilities.",
        "SampleExtensionInfo"
      ),
      CapabilityData = list(
        ReInject = list(
          DisplayRowNumber = row,
          OriginalRawFileNameWithoutExtension = raw_file,
          DisplayLabel = label
        )
      )
    ),
    auto_unbox = TRUE
  )
}

json_record_strings <- function(number) {
  c(
    paste0("R", number, "A"),
    paste0("sample", number),
    as.character(100L + number),
    as.character(200L + number),
    paste0("Q", number, "C"),
    as.character(300L + number),
    as.character(400L + number),
    paste0("C:\\method", number),
    paste0("sample", number, "."),
    paste0("C:\\data", number),
    paste0("R", number, "A"),
    sample_extension_json(number, paste0("sample", number), number)
  )
}
