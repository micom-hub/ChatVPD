# Helpers to normalize fields and responses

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
  missing_codes = character()
) {
  if (!is.character(missing_codes) || anyNA(missing_codes)) {
    stop(
      "`missing_codes` must be a character vector without missing values.",
      call. = FALSE
    )
  }

  if (is.null(value) || length(value) == 0L) {
    return(NA_character_)
  }

  if (
    length(value) != 1L ||
      !is.atomic(value) ||
      !is.null(dim(value))
  ) {
    stop(
      "`value` must be one atomic source value.",
      call. = FALSE
    )
  }

  if (is.na(value)) {
    return(NA_character_)
  }

  value <- trimws(as.character(value))

  if (!nzchar(value)) {
    return(NA_character_)
  }

  codes <- toupper(trimws(missing_codes))

  if (toupper(value) %in% codes) {
    return(NA_character_)
  }

  value
}

# Supply with what counts as yes, no, unknown, or missing
#
normalize_yes_no_unknown <- function(
  value,
  yes_codes = character(),
  no_codes = character(),
  unknown_codes = character(),
  missing_codes = character()
) {
  code_sets <- list(
    yes = yes_codes,
    no = no_codes,
    unknown = unknown_codes,
    missing = missing_codes
  )

  for (code_name in names(code_sets)) {
    codes <- code_sets[[code_name]]

    if (!is.character(codes) || anyNA(codes)) {
      stop(
        "`",
        code_name,
        "_codes` must be a character vector without missing values.",
        call. = FALSE
      )
    }

    code_sets[[code_name]] <- unique(toupper(trimws(codes)))
  }

  # Blank text is always missing. Do not allow another category to claim it.
  if (
    any(vapply(
      code_sets[c("yes", "no", "unknown")],
      function(x) any(!nzchar(x)),
      logical(1)
    ))
  ) {
    stop(
      "Yes, no, and unknown code sets cannot contain blank values.",
      call. = FALSE
    )
  }

  all_codes <- unlist(code_sets, use.names = FALSE)

  if (anyDuplicated(all_codes)) {
    stop(
      "Configured code sets must not overlap.",
      call. = FALSE
    )
  }

  value <- normalize_text_value(
    value,
    missing_codes = code_sets$missing
  )

  if (is.na(value)) {
    return("missing")
  }

  value <- toupper(value)

  if (value %in% code_sets$yes) {
    return("yes")
  }

  if (value %in% code_sets$no) {
    return("no")
  }

  if (value %in% code_sets$unknown) {
    return("unknown")
  }

  "unrecognized"
}


# =========================================================================
# Safe row-value access
# =========================================================================

row_value <- function(
  row,
  column_name,
  missing_codes = character()
) {
  validate_data_frame(row)

  if (nrow(row) != 1L) {
    stop(
      "`row` must contain exactly one row.",
      call. = FALSE
    )
  }

  if (is.null(column_name)) {
    return(NA_character_)
  }

  if (!is_one_string(column_name)) {
    stop(
      "`column_name` must be NULL or one nonempty character value.",
      call. = FALSE
    )
  }

  if (!column_name %in% names(row)) {
    return(NA_character_)
  }

  normalize_text_value(
    row[[column_name]],
    missing_codes = missing_codes
  )
}

# Remove explicit NULLs, preserve missing/empty
compact_nulls <- function(x) {
  if (!is.list(x)) {
    return(x)
  }

  if (is.data.frame(x)) {
    stop(
      "`compact_nulls()` expects nested lists, not data frames.",
      call. = FALSE
    )
  }

  cleaned <- lapply(x, compact_nulls)

  # Unnamed lists represent arrays; preserve their positions.
  if (is.null(names(x))) {
    return(cleaned)
  }

  keep <- !vapply(cleaned, is.null, logical(1))

  cleaned[keep]
}

# Source value parsers ------
# =========================================================================
# Date parsing
# =========================================================================
# Normalize one complete source date to YYYY-MM-DD.
#
# Supported text formats:
# - YYYY-MM-DD
# - M/D/YYYY or MM/DD/YYYY
#
# Unsupported or invalid dates return NA_character_.
# Two-digit years, timestamps, partial dates, and relative dates are
# deliberately unsupported. Preserve original text separately.

parse_source_date <- function(value) {
  value <- normalize_text_value(value)

  if (is.na(value)) {
    return(NA_character_)
  }

  if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", value)) {
    canonical <- value
  } else if (grepl("^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}$", value)) {
    parts <- as.integer(strsplit(value, "/", fixed = TRUE)[[1]])

    canonical <- sprintf(
      "%04d-%02d-%02d",
      parts[[3]],
      parts[[1]],
      parts[[2]]
    )
  } else {
    return(NA_character_)
  }

  parsed <- suppressWarnings(
    as.Date(canonical, format = "%Y-%m-%d")
  )

  if (is.na(parsed)) {
    return(NA_character_)
  }

  # Round-trip validation prevents acceptance of normalized invalid dates.
  if (!identical(format(parsed, "%Y-%m-%d"), canonical)) {
    return(NA_character_)
  }

  canonical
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
  missing_codes = character()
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

  locations <- gregexpr(
    "\\[[0-9]+\\]",
    value,
    perl = TRUE
  )[[1]]

  if (length(locations) == 1L && locations[[1]] == -1L) {
    return(tibble::tibble(
      source_index = 0L,
      value = value,
      was_indexed = FALSE
    ))
  }

  prefix <- substr(value, 1L, locations[[1]] - 1L)

  if (nzchar(trimws(prefix))) {
    stop(
      "Indexed source text contains content before the first index marker.",
      call. = FALSE
    )
  }

  marker_lengths <- attr(locations, "match.length")
  marker_text <- regmatches(value, list(locations))[[1]]

  indexes <- suppressWarnings(as.integer(
    sub("^\\[([0-9]+)\\]$", "\\1", marker_text)
  ))

  if (anyNA(indexes)) {
    stop(
      "A source index is outside the supported integer range.",
      call. = FALSE
    )
  }

  if (anyDuplicated(indexes)) {
    stop(
      "An indexed source cell contains duplicated source indexes.",
      call. = FALSE
    )
  }

  starts <- locations + marker_lengths
  ends <- c(locations[-1L] - 1L, nchar(value))

  values <- vapply(
    seq_along(starts),
    function(i) substr(value, starts[[i]], ends[[i]]),
    character(1)
  )

  values <- vapply(
    values,
    normalize_text_value,
    character(1),
    missing_codes = missing_codes
  )

  keep <- !is.na(values)

  tibble::tibble(
    source_index = indexes[keep],
    value = unname(values[keep]),
    was_indexed = rep(TRUE, sum(keep))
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

# Align parallel source fields by explicit source index.
#
# All populated fields must use the same structure:
# - all indexed: align by explicit index;
# - all unindexed: create one record at index 0.
#
# Missing fields do not affect this determination.
# Missing roles are omitted from individual output records.

align_indexed_fields <- function(values_by_role) {
  valid_names <- is.list(values_by_role) &&
    !is.data.frame(values_by_role) &&
    !is.null(names(values_by_role)) &&
    !anyNA(names(values_by_role)) &&
    all(nzchar(trimws(names(values_by_role)))) &&
    !anyDuplicated(names(values_by_role))

  if (!valid_names) {
    stop(
      "`values_by_role` must be a named list with unique, ",
      "nonempty role names.",
      call. = FALSE
    )
  }

  if ("source_index" %in% names(values_by_role)) {
    stop(
      "`source_index` is reserved and cannot be used as a role name.",
      call. = FALSE
    )
  }

  parsed_by_role <- lapply(
    values_by_role,
    parse_indexed_values
  )

  populated <- vapply(
    parsed_by_role,
    function(x) nrow(x) > 0L,
    logical(1)
  )

  if (!any(populated)) {
    return(list())
  }

  indexed <- vapply(
    parsed_by_role[populated],
    function(x) all(x$was_indexed),
    logical(1)
  )

  if (any(indexed) && !all(indexed)) {
    stop(
      "Populated roles mix indexed and unindexed values. ",
      "Their linkage cannot be determined safely.",
      call. = FALSE
    )
  }

  all_indices <- sort(unique(unlist(
    lapply(parsed_by_role, function(x) x$source_index),
    use.names = FALSE
  )))

  lapply(all_indices, function(index) {
    record <- list(source_index = index)

    for (role in names(parsed_by_role)) {
      parsed <- parsed_by_role[[role]]
      position <- match(index, parsed$source_index)

      if (!is.na(position)) {
        record[[role]] <- parsed$value[[position]]
      }
    }

    record
  })
}


# Extract source reference
source_reference <- function(
  column,
  parsed_value,
  source_cell_value = NULL,
  source_index = NULL,
  role = NULL
) {
  if (!is_one_string(column)) {
    stop(
      "`column` must be one nonempty character value.",
      call. = FALSE
    )
  }

  if (is_missing_text_scalar(parsed_value)) {
    return(NULL)
  }

  reference <- list(
    column = column,
    parsed_value = as.character(parsed_value)
  )

  if (!is.null(source_cell_value)) {
    if (
      length(source_cell_value) != 1L ||
        !is.atomic(source_cell_value) ||
        !is.null(dim(source_cell_value))
    ) {
      stop(
        "`source_cell_value` must be one atomic value or NULL.",
        call. = FALSE
      )
    }

    reference$source_cell_value <- as.character(source_cell_value)
  }

  if (!is.null(source_index)) {
    valid_index <- is.numeric(source_index) &&
      length(source_index) == 1L &&
      !is.na(source_index) &&
      is.finite(source_index) &&
      source_index >= 0 &&
      source_index == floor(source_index) &&
      source_index <= .Machine$integer.max

    if (!valid_index) {
      stop(
        "`source_index` must be a nonnegative whole number ",
        "within the supported integer range.",
        call. = FALSE
      )
    }

    reference$source_index <- as.integer(source_index)
  }

  if (!is.null(role)) {
    if (!is_one_string(role)) {
      stop(
        "`role` must be NULL or one nonempty character value.",
        call. = FALSE
      )
    }

    reference$role <- role
  }

  reference
}
