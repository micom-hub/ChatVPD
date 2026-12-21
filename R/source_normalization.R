default_missing_codes <- function() {
  c(
    "",
    "NA",
    "N/A",
    "NULL",
    "NONE",
    "NOT PROVIDED",
    "NO INFO PROVIDED"
  )
}


default_unknown_codes <- function() {
  c(
    "U",
    "UNK",
    "UNKNOWN",
    "UNABLE TO RECALL",
    "DOESN'T REMEMBER",
    "DOES NOT REMEMBER"
  )
}


default_yes_codes <- function() {
  c(
    "Y",
    "YES",
    "TRUE",
    "T",
    "1",
    "CHECKED"
  )
}


default_no_codes <- function() {
  c(
    "N",
    "NO",
    "FALSE",
    "F",
    "0",
    "NOTTRAVEL"
  )
}


is_missing_text_scalar <- function(x) {
  if (is.null(x) || length(x) == 0L) {
    return(TRUE)
  }

  if (length(x) != 1L) {
    stop(
      paste0(
        "Expected one text value but received ",
        length(x),
        " values."
      ),
      call. = FALSE
    )
  }

  x <- as.character(x)

  if (is.na(x)) {
    return(TRUE)
  }

  !nzchar(trimws(x))
}


normalize_text_value <- function(
  value,
  missing_codes = default_missing_codes()
) {
  if (length(value) == 0L || is.null(value) || is.na(value[[1]])) {
    return(NA_character_)
  }

  value <- trimws(as.character(value[[1]]))

  if (!nzchar(value)) {
    return(NA_character_)
  }

  if (toupper(value) %in% toupper(missing_codes)) {
    return(NA_character_)
  }

  value
}


normalize_yes_no_unknown <- function(
  value,
  yes_codes = default_yes_codes(),
  no_codes = default_no_codes(),
  unknown_codes = default_unknown_codes(),
  missing_codes = default_missing_codes()
) {
  value <- normalize_text_value(
    value,
    missing_codes = missing_codes
  )

  if (is.na(value)) {
    return("missing")
  }

  normalized <- toupper(trimws(value))

  if (normalized %in% toupper(yes_codes)) {
    return("yes")
  }

  if (normalized %in% toupper(no_codes)) {
    return("no")
  }

  if (normalized %in% toupper(unknown_codes)) {
    return("unknown")
  }

  "unrecognized"
}

# =========================================================================
# Safe row-value access
# =========================================================================

row_value <- function(row, column_name) {
  if (
    is.null(column_name) ||
      !column_name %in% names(row)
  ) {
    return(NA_character_)
  }

  normalize_text_value(
    row[[column_name]]
  )
}

# return compact null list but also emptiness could be valid "no-exposure" data
compact_nulls <- function(x) {
  if (!is.list(x)) {
    return(x)
  }

  cleaned <- lapply(
    x,
    compact_nulls
  )

  keep <- vapply(
    cleaned,
    function(value) {
      if (is.null(value)) {
        return(FALSE)
      }

      # Preserve empty lists and vectors. In JSON, these may represent valid
      # empty collections such as no explicit events or no affirmative foods.
      if (length(value) == 0L) {
        return(TRUE)
      }

      if (
        is.character(value) &&
          length(value) == 1L &&
          is.na(value)
      ) {
        return(FALSE)
      }

      TRUE
    },
    FUN.VALUE = logical(1)
  )

  cleaned[keep]
}

# Source value parsers ------
# =========================================================================
# Date parsing
# =========================================================================
parse_source_date <- function(value) {
  value <- normalize_text_value(value)

  if (is.na(value)) {
    return(NA_character_)
  }

  date_formats <- c(
    "%m/%d/%Y",
    "%Y-%m-%d",
    "%m/%d/%y"
  )

  for (date_format in date_formats) {
    parsed_date <- suppressWarnings(
      as.Date(
        value,
        format = date_format
      )
    )

    if (!is.na(parsed_date)) {
      return(
        base::format(
          parsed_date,
          format = "%Y-%m-%d"
        )
      )
    }
  }

  # The original date text remains available elsewhere. This function
  # returns only a confidently normalized date.
  NA_character_
}

# =========================================================================
# Indexed multi-value parsing
# =========================================================================

# MDSS cells may contain:
#
#   [0]Taco Bell[1]Jimmy John's
#
# or:
#
#   [1]07/01/2026[2]07/03/2026
#
# Sometimes they don't start at 0 and sometimes they skip vals
parse_indexed_values <- function(
  value,
  missing_codes = default_missing_codes()
) {
  empty_result <- tibble::tibble(
    source_index = integer(),
    value = character(),
    was_indexed = logical()
  )

  value <- normalize_text_value(
    value,
    missing_codes = missing_codes
  )

  if (is.na(value)) {
    return(empty_result)
  }

  # Match numeric MDSS index markers such as [0], [1], and [12].
  marker_locations <- gregexpr(
    pattern = "\\[[0-9]+\\]",
    text = value,
    perl = TRUE
  )[[1]]

  # gregexpr() returns -1 when there are no matching markers.
  has_markers <- !(length(marker_locations) == 1L &&
    identical(marker_locations[[1]], -1L))

  if (!has_markers) {
    return(
      tibble::tibble(
        source_index = 0L,
        value = value,
        was_indexed = FALSE
      )
    )
  }

  marker_lengths <- attr(
    marker_locations,
    "match.length"
  )

  marker_text <- regmatches(
    value,
    list(marker_locations)
  )[[1]]

  # Extract only the digits captured between the brackets.
  #
  # This is safer than deleting bracket characters with gsub() and then
  # coercing whatever remains.
  index_text <- sub(
    pattern = "^\\[([0-9]+)\\]$",
    replacement = "\\1",
    x = marker_text,
    perl = TRUE
  )

  source_indices <- suppressWarnings(
    as.integer(index_text)
  )

  if (anyNA(source_indices)) {
    invalid_markers <- marker_text[
      is.na(source_indices)
    ]

    stop(
      paste0(
        "An indexed MDSS cell contains markers that could not be parsed ",
        "as integers.\n",
        "Cell value: ",
        value,
        "\n",
        "Invalid markers: ",
        paste(
          invalid_markers,
          collapse = ", "
        )
      ),
      call. = FALSE
    )
  }

  if (anyDuplicated(source_indices)) {
    duplicated_indices <- unique(
      source_indices[
        duplicated(source_indices)
      ]
    )

    stop(
      paste0(
        "An indexed MDSS cell contains duplicated source indexes.\n",
        "Cell value: ",
        value,
        "\n",
        "Duplicated indexes: ",
        paste(
          duplicated_indices,
          collapse = ", "
        )
      ),
      call. = FALSE
    )
  }

  # Values begin immediately after each marker.
  value_starts <- marker_locations +
    marker_lengths

  # Each value ends immediately before the next marker. The final value ends
  # at the end of the source string.
  value_ends <- c(
    marker_locations[-1L] - 1L,
    nchar(value)
  )

  parsed_values <- mapply(
    FUN = function(start, end) {
      substr(
        value,
        start = start,
        stop = end
      )
    },
    start = value_starts,
    end = value_ends,
    USE.NAMES = FALSE
  )

  parsed_values <- trimws(
    parsed_values
  )

  keep <- !is.na(parsed_values) &
    nzchar(parsed_values) &
    !toupper(parsed_values) %in%
      toupper(missing_codes)

  tibble::tibble(
    source_index = source_indices[keep],
    value = parsed_values[keep],
    was_indexed = rep(
      TRUE,
      sum(keep)
    )
  )
}

# =========================================================================
# Indexed multi-value parsing
# =========================================================================

# MDSS cells may contain:
#
#   [0]Taco Bell[1]Jimmy John's
#
# or:
#
#   [1]07/01/2026[2]07/03/2026
#
# Sometimes they don't start at 0 and sometimes they skip vals
parse_indexed_values <- function(
  value,
  missing_codes = default_missing_codes()
) {
  empty_result <- tibble::tibble(
    source_index = integer(),
    value = character(),
    was_indexed = logical()
  )

  value <- normalize_text_value(
    value,
    missing_codes = missing_codes
  )

  if (is.na(value)) {
    return(empty_result)
  }

  # Match numeric MDSS index markers such as [0], [1], and [12].
  marker_locations <- gregexpr(
    pattern = "\\[[0-9]+\\]",
    text = value,
    perl = TRUE
  )[[1]]

  # gregexpr() returns -1 when there are no matching markers.
  has_markers <- !(length(marker_locations) == 1L &&
    identical(marker_locations[[1]], -1L))

  if (!has_markers) {
    return(
      tibble::tibble(
        source_index = 0L,
        value = value,
        was_indexed = FALSE
      )
    )
  }

  marker_lengths <- attr(
    marker_locations,
    "match.length"
  )

  marker_text <- regmatches(
    value,
    list(marker_locations)
  )[[1]]

  # Extract only the digits captured between the brackets.
  #
  # This is safer than deleting bracket characters with gsub() and then
  # coercing whatever remains.
  index_text <- sub(
    pattern = "^\\[([0-9]+)\\]$",
    replacement = "\\1",
    x = marker_text,
    perl = TRUE
  )

  source_indices <- suppressWarnings(
    as.integer(index_text)
  )

  if (anyNA(source_indices)) {
    invalid_markers <- marker_text[
      is.na(source_indices)
    ]

    stop(
      paste0(
        "An indexed MDSS cell contains markers that could not be parsed ",
        "as integers.\n",
        "Cell value: ",
        value,
        "\n",
        "Invalid markers: ",
        paste(
          invalid_markers,
          collapse = ", "
        )
      ),
      call. = FALSE
    )
  }

  if (anyDuplicated(source_indices)) {
    duplicated_indices <- unique(
      source_indices[
        duplicated(source_indices)
      ]
    )

    stop(
      paste0(
        "An indexed MDSS cell contains duplicated source indexes.\n",
        "Cell value: ",
        value,
        "\n",
        "Duplicated indexes: ",
        paste(
          duplicated_indices,
          collapse = ", "
        )
      ),
      call. = FALSE
    )
  }

  # Values begin immediately after each marker.
  value_starts <- marker_locations +
    marker_lengths

  # Each value ends immediately before the next marker. The final value ends
  # at the end of the source string.
  value_ends <- c(
    marker_locations[-1L] - 1L,
    nchar(value)
  )

  parsed_values <- mapply(
    FUN = function(start, end) {
      substr(
        value,
        start = start,
        stop = end
      )
    },
    start = value_starts,
    end = value_ends,
    USE.NAMES = FALSE
  )

  parsed_values <- trimws(
    parsed_values
  )

  keep <- !is.na(parsed_values) &
    nzchar(parsed_values) &
    !toupper(parsed_values) %in%
      toupper(missing_codes)

  tibble::tibble(
    source_index = source_indices[keep],
    value = parsed_values[keep],
    was_indexed = rep(
      TRUE,
      sum(keep)
    )
  )
}

#' Parse a scalar or indexed multi-value source cell
#'
#' @param value One source-cell value.
#'
#' @return A named character vector. Names are source indexes.
parse_multivalue_cell <- function(value) {
  parsed <- parse_indexed_values(value)

  if (nrow(parsed) == 0L) {
    return(
      stats::setNames(
        character(),
        character()
      )
    )
  }

  if (anyNA(parsed$source_index)) {
    stop(
      "Parsed source indexes must not contain missing values.",
      call. = FALSE
    )
  }

  if (anyDuplicated(parsed$source_index)) {
    stop(
      "Parsed source indexes must be unique within a cell.",
      call. = FALSE
    )
  }

  stats::setNames(
    parsed$value,
    as.character(parsed$source_index)
  )
}

align_indexed_fields <- function(values_by_role) {
  if (
    !is.list(values_by_role) ||
      is.null(names(values_by_role)) ||
      anyNA(names(values_by_role)) ||
      any(!nzchar(names(values_by_role))) ||
      anyDuplicated(names(values_by_role))
  ) {
    stop(
      paste0(
        "`values_by_role` must be a named list with unique, ",
        "nonempty names."
      ),
      call. = FALSE
    )
  }

  role_names <- names(values_by_role)

  parsed_by_role <- vector(
    mode = "list",
    length = length(values_by_role)
  )

  names(parsed_by_role) <- role_names

  for (role_index in seq_along(values_by_role)) {
    role_name <- role_names[[role_index]]

    parsed <- parse_indexed_values(
      values_by_role[[role_index]]
    )

    if (anyNA(parsed$source_index)) {
      stop(
        paste0(
          "Role `",
          role_name,
          "` produced a missing source index."
        ),
        call. = FALSE
      )
    }

    if (anyDuplicated(parsed$source_index)) {
      duplicated_indices <- unique(
        parsed$source_index[
          duplicated(parsed$source_index)
        ]
      )

      stop(
        paste0(
          "Role `",
          role_name,
          "` contains duplicated source indexes: ",
          paste(
            duplicated_indices,
            collapse = ", "
          ),
          "."
        ),
        call. = FALSE
      )
    }

    parsed_by_role[[role_index]] <- parsed
  }

  all_indices <- unique(
    unlist(
      lapply(
        parsed_by_role,
        function(parsed) {
          parsed$source_index
        }
      ),
      use.names = FALSE
    )
  )

  if (length(all_indices) == 0L) {
    return(list())
  }

  # source_index is already an integer, so no additional coercion is needed.
  all_indices <- sort(
    all_indices,
    na.last = NA
  )

  aligned_records <- vector(
    mode = "list",
    length = length(all_indices)
  )

  for (index_position in seq_along(all_indices)) {
    current_index <- all_indices[[index_position]]

    aligned_record <- list(
      source_index = current_index
    )

    for (role_name in role_names) {
      parsed_role <- parsed_by_role[[role_name]]

      matches <- which(
        parsed_role$source_index == current_index
      )

      if (length(matches) == 0L) {
        aligned_record[[role_name]] <- NULL
        next
      }

      if (length(matches) > 1L) {
        stop(
          paste0(
            "Role `",
            role_name,
            "` contains more than one value at source index ",
            current_index,
            "."
          ),
          call. = FALSE
        )
      }

      aligned_record[[role_name]] <-
        parsed_role$value[[matches[[1]]]]
    }

    aligned_records[[index_position]] <-
      aligned_record
  }

  aligned_records
}


# Extract source reference
source_reference <- function(
  column,
  parsed_value,
  source_cell_value = NULL,
  source_index = NULL,
  role = NULL
) {
  if (is_missing_text_scalar(column)) {
    return(NULL)
  }

  if (is_missing_text_scalar(parsed_value)) {
    return(NULL)
  }

  reference <- list(
    column = as.character(column),
    parsed_value = as.character(parsed_value)
  )

  # Preserve the complete original cell. For an indexed MDSS field, this
  # may be something such as:
  #
  #   [0]Taco Bell[1]Jimmy Johns
  #
  # while parsed_value is only the value associated with this event.
  if (!is_missing_text_scalar(source_cell_value)) {
    reference[["source_cell_value"]] <-
      as.character(source_cell_value)
  }

  if (
    !is.null(source_index) &&
      length(source_index) == 1L &&
      !is.na(source_index)
  ) {
    reference[["source_index"]] <-
      as.integer(source_index)
  }

  if (!is_missing_text_scalar(role)) {
    reference[["role"]] <-
      as.character(role)
  }

  reference
}
