#' Extract printable UTF-16LE strings from a binary file
#'
#' Finds runs of printable ASCII characters encoded as UTF-16LE and records
#' their zero-based byte offsets.
#'
#' @param path A length-one character string giving the input file path.
#' @param min_length The minimum number of characters in a returned string.
#'
#' @return A data frame with `offset`, `end_offset`, and `text` columns.
#' @noRd
.extract_utf16_strings <- function(path, min_length = 3L) {
  con <- file(path, open = "rb")
  on.exit(close(con))

  n_bytes <- file.info(path)$size
  x <- readBin(con, what = "raw", n = n_bytes)
  bytes <- as.integer(x)
  n <- length(bytes)

  result <- list()
  i <- 1L
  j <- 1L

  while (i < n) {
    is_char <-
      bytes[i] >= 32L &&
      bytes[i] <= 126L &&
      bytes[i + 1L] == 0L

    if (!is_char) {
      i <- i + 1L
      next
    }

    start <- i
    chars <- integer()

    while (
      i < n &&
      bytes[i] >= 32L &&
      bytes[i] <= 126L &&
      bytes[i + 1L] == 0L
    ) {
      chars <- c(chars, bytes[i])
      i <- i + 2L
    }

    if (length(chars) >= min_length) {
      result[[j]] <- data.frame(
        offset = start - 1L,
        end_offset = i - 1L,
        text = rawToChar(as.raw(chars)),
        stringsAsFactors = FALSE
      )
      j <- j + 1L
    }
  }

  if (length(result) == 0L) {
    return(data.frame(
      offset = integer(),
      end_offset = integer(),
      text = character()
    ))
  }

  do.call(rbind, result)
}
