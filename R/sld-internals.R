`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L) y else x
}

.user_field_names <- c(
  "batch", "block", "class", "injOrder", "sampleOrder"
)

.user_fields_at_method <- function(strings, method_idx) {
  values <- rep(NA_character_, length(.user_field_names))
  names(values) <- .user_field_names

  header_idx <- match(.user_field_names, strings$text)
  present_fields <- .user_field_names[!is.na(header_idx)]
  present_fields <- present_fields[
    order(header_idx[match(present_fields, .user_field_names)])
  ]

  n_fields <- length(present_fields)
  has_values <-
    n_fields > 0L &&
    !is.na(method_idx) &&
    method_idx > n_fields

  if (has_values) {
    value_idx <- seq.int(method_idx - n_fields, method_idx - 1L)
    values[present_fields] <- strings$text[value_idx]

    # The byte following sampleOrder is a structural quote in legacy
    # files, but it is adjacent enough to be read as part of the string.
    if ("sampleOrder" %in% present_fields) {
      values["sampleOrder"] <- sub('"$', "", values["sampleOrder"])
    }
  }

  values
}

.convert_user_fields <- function(result) {
  for (field in .user_field_names) {
    result[[field]] <- utils::type.convert(result[[field]], as.is = TRUE)
  }

  result
}

# Parse the non-JSON layout used by older Xcalibur SLD files.
.parse_legacy_sld <- function(strings) {
  is_path <- function(x) {
    has_drive <- nchar(x) >= 3L &
      substr(x, 2L, 2L) == ":" &
      substr(x, 3L, 3L) %in% c("\\", "/")

    has_drive | startsWith(x, "\\\\")
  }

  path_idx <- which(is_path(strings$text))
  method_idx <- path_idx[
    path_idx + 2L <= nrow(strings) &
      is_path(strings$text[pmin(path_idx + 2L, nrow(strings))])
  ]

  if (length(method_idx) == 0L) {
    stop("No supported Xcalibur sequence records found.")
  }

  records <- lapply(seq_along(method_idx), function(k) {
    idx <- method_idx[k]
    file_name <- strings$text[idx + 1L]
    position <- if (idx + 3L <= nrow(strings)) {
      strings$text[idx + 3L]
    } else {
      NA_character_
    }
    user_fields <- .user_fields_at_method(strings, idx)

    data.frame(
      row = k,
      raw_file = sub("[.]$", "", file_name),
      sequence_name = file_name,
      rack = position,
      vial = position,
      method_path = strings$text[idx],
      data_path = strings$text[idx + 2L],
      batch = unname(user_fields["batch"]),
      block = unname(user_fields["block"]),
      class = unname(user_fields["class"]),
      injOrder = unname(user_fields["injOrder"]),
      sampleOrder = unname(user_fields["sampleOrder"]),
      display_label = k,
      json_offset = NA_integer_,
      strings_before_json = NA_integer_,
      stringsAsFactors = FALSE
    )
  })

  result <- do.call(rbind, records)
  rownames(result) <- NULL
  .convert_user_fields(result)
}
