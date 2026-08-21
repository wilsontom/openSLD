#' Parse a Thermo Xcalibur SLD sequence file
#'
#' Extract sequence records and associated metadata from legacy and JSON-based
#' Thermo Scientific Xcalibur sequence list (`.sld`) files.
#'
#' @param path A length-one character string giving the path to an SLD file.
#'
#' @return A data frame with one row per sequence entry and the columns
#'   `row`, `raw_file`, `sequence_name`, `rack`, `vial`, `method_path`,
#'   `data_path`, `batch`, `block`, `class`, `injOrder`, `sampleOrder`,
#'   `display_label`, `json_offset`, and `strings_before_json`. User-defined
#'   fields that are absent from the file are returned as `NA`.
#'
#' @examples
#' path <- system.file("extdata", "example-sequence.sld", package = "openSLD")
#' sequence <- parse_thermo_sld(path)
#' head(sequence)
#'
#' @export
parse_thermo_sld <- function(path) {
  all_strings <- .extract_utf16_strings(path, min_length = 1L)
  strings <- all_strings[nchar(all_strings$text) >= 3L, , drop = FALSE]

  is_json <- grepl(
    '^\\{"\\$type":"Thermo\\.Xcalibur\\.Common\\.Models\\.Experiment\\.Capabilities\\.SampleExtensionInfo',
    strings$text
  )
  json_idx <- which(is_json)

  if (length(json_idx) == 0L) {
    return(.parse_legacy_sld(all_strings))
  }

  records <- vector("list", length(json_idx))

  for (k in seq_along(json_idx)) {
    idx <- json_idx[k]
    obj <- tryCatch(
      jsonlite::fromJSON(strings$text[idx], simplifyVector = FALSE),
      error = function(e) NULL
    )

    if (is.null(obj)) {
      warning(sprintf(
        "Could not parse JSON at offset %s",
        strings$offset[idx]
      ))
      next
    }

    reinject <- obj$CapabilityData$ReInject
    if (is.null(reinject)) {
      next
    }

    if (k == 1L) {
      candidate_idx <- which(strings$offset < strings$offset[idx])
    } else {
      previous_json_idx <- json_idx[k - 1L]
      candidate_idx <- which(
        strings$offset > strings$end_offset[previous_json_idx] &
          strings$offset < strings$offset[idx]
      )
    }

    candidates <- strings[candidate_idx, , drop = FALSE]
    candidates <- candidates[
      !grepl("^\\{", candidates$text),
      ,
      drop = FALSE
    ]

    if (nrow(candidates) >= 5L) {
      field_rows <- utils::tail(candidates, 5L)
      fields <- field_rows$text

      rack <- fields[1]
      method_path <- fields[2]
      sequence_name <- fields[3]
      data_path <- fields[4]
      vial <- fields[5]
      method_idx <- match(field_rows$offset[2], all_strings$offset)
      user_fields <- .user_fields_at_method(all_strings, method_idx)
    } else {
      warning(sprintf(
        "Row %s has only %d surrounding strings",
        reinject$DisplayRowNumber %||% NA,
        nrow(candidates)
      ))

      rack <- NA_character_
      method_path <- NA_character_
      sequence_name <- NA_character_
      data_path <- NA_character_
      vial <- NA_character_
      user_fields <- stats::setNames(
        rep(NA_character_, length(.user_field_names)),
        .user_field_names
      )
    }

    records[[k]] <- data.frame(
      row = reinject$DisplayRowNumber %||% NA_integer_,
      raw_file = reinject$OriginalRawFileNameWithoutExtension %||%
        NA_character_,
      sequence_name = sequence_name,
      rack = rack,
      vial = vial,
      method_path = method_path,
      data_path = data_path,
      batch = unname(user_fields["batch"]),
      block = unname(user_fields["block"]),
      class = unname(user_fields["class"]),
      injOrder = unname(user_fields["injOrder"]),
      sampleOrder = unname(user_fields["sampleOrder"]),
      display_label = reinject$DisplayLabel %||% NA_integer_,
      json_offset = strings$offset[idx],
      strings_before_json = nrow(candidates),
      stringsAsFactors = FALSE
    )
  }

  records <- Filter(Negate(is.null), records)
  if (length(records) == 0L) {
    stop("No readable Xcalibur SampleExtensionInfo records found.")
  }

  result <- do.call(rbind, records)
  rownames(result) <- NULL
  .convert_user_fields(result)
}
