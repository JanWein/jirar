# Flattening Jira JSON into tidy tibbles --------------------------------------

# Recursively flatten a parsed-JSON value into a flat, named list of length-1
# atomic values, building snake_case column names by joining the path with "_".
#
# * Scalars become a single column.
# * Objects (named lists) are recursed into, prefixing keys with the path.
# * Arrays of scalars are collapsed to a comma-separated string.
# * Arrays of objects collapse each shared sub-key to a comma-separated string
#   (e.g. `components` -> `components_name`, `components_id`), matching the
#   column convention popularised by JirAgileR.
# * Atlassian Document Format bodies are converted to plain text.
flatten_node <- function(x, prefix = NULL) {
  if (is.null(x) || (is.list(x) && length(x) == 0L)) {
    return(list())
  }

  if (is_adf(x)) {
    return(rlang::set_names(list(adf_to_text(x)), prefix))
  }

  if (is.list(x)) {
    nms <- names(x)
    is_object <- !is.null(nms) && any(nzchar(nms))

    if (is_object) {
      out <- list()
      for (key in nms) {
        out <- c(out, flatten_node(x[[key]], join_name(prefix, key)))
      }
      return(out)
    }

    # Unnamed list == JSON array.
    if (all(vapply(x, is_scalar_atomic, logical(1)))) {
      return(rlang::set_names(
        list(paste(vapply(x, as.character, character(1)), collapse = ", ")),
        prefix
      ))
    }

    # Array of objects: collapse each shared sub-key.
    subkeys <- unique(unlist(lapply(x, names), use.names = FALSE))
    subkeys <- subkeys[!is.na(subkeys) & nzchar(subkeys)]
    out <- list()
    for (key in subkeys) {
      vals <- vapply(
        x,
        function(el) {
          v <- el[[key]]
          if (is_scalar_atomic(v)) as.character(v) else NA_character_
        },
        character(1)
      )
      vals <- vals[!is.na(vals)]
      out[[join_name(prefix, key)]] <-
        if (length(vals)) paste(vals, collapse = ", ") else NA_character_
    }
    return(out)
  }

  # Atomic.
  if (length(x) == 1L) {
    rlang::set_names(list(x), prefix)
  } else {
    rlang::set_names(list(paste(x, collapse = ", ")), prefix)
  }
}

# Is this value an Atlassian Document Format rich-text body?
is_adf <- function(x) {
  is.list(x) &&
    identical(x[["type"]], "doc") &&
    !is.null(x[["content"]])
}

# Recursively extract plain text from an Atlassian Document Format node.
adf_to_text <- function(node) {
  if (is.null(node)) {
    return("")
  }
  if (is.character(node)) {
    return(paste(node, collapse = ""))
  }

  out <- node[["text"]] %||% ""
  content <- node[["content"]]
  if (is.list(content)) {
    children <- vapply(content, adf_to_text, character(1))
    out <- paste0(out, paste(children, collapse = ""))
  }

  block <- c(
    "paragraph", "heading", "blockquote", "codeBlock", "rule",
    "listItem", "tableRow", "panel"
  )
  if ((node[["type"]] %||% "") %in% block) {
    out <- paste0(out, "\n")
  }
  out
}

# Matches a full Jira ISO 8601 datetime (date, time with seconds, and offset).
iso8601_re <- "^\\d{4}-\\d{2}-\\d{2}T\\d{2}:\\d{2}:\\d{2}.*[+-]\\d{2}:?\\d{2}$"

# Parse any flattened value that looks like a Jira ISO 8601 datetime into
# POSIXct. A value that matches the shape but fails to parse is left untouched.
parse_dates <- function(flat) {
  for (nm in names(flat)) {
    v <- flat[[nm]]
    if (is.character(v) && length(v) == 1L && !is.na(v) && grepl(iso8601_re, v)) {
      parsed <- parse_jira_datetime(v)
      if (!is.na(parsed)) {
        flat[[nm]] <- parsed
      }
    }
  }
  flat
}

parse_jira_datetime <- function(x) {
  # Jira emits offsets as +0100 or +01:00; strip a colon in the offset so %z
  # parses on every platform.
  x <- sub("([+-]\\d{2}):(\\d{2})$", "\\1\\2", x)
  as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%OS%z", tz = "UTC")
}

# Build a one-row tibble from a flattened, date-parsed named list.
flat_to_row <- function(flat) {
  flat <- parse_dates(flat)
  if (!length(flat)) {
    return(tibble::tibble())
  }
  tibble::as_tibble(flat)
}

# Flatten a list of issues (from a search) into a one-row-per-issue tibble.
flatten_issues <- function(issues) {
  if (!length(issues)) {
    return(tibble::tibble(issue_id = character(), key = character()))
  }
  rows <- lapply(issues, function(issue) {
    base <- list(
      issue_id = issue$id %||% NA_character_,
      key = issue$key %||% NA_character_
    )
    fields <- flatten_node(issue$fields %||% list())
    flat_to_row(c(base, fields))
  })
  tibble::as_tibble(vctrs::vec_rbind(!!!rows))
}

# Flatten a list of arbitrary records (projects, fields, dashboards, ...) into a
# one-row-per-record tibble.
flatten_records <- function(records) {
  if (!length(records)) {
    return(tibble::tibble())
  }
  rows <- lapply(records, function(record) flat_to_row(flatten_node(record)))
  tibble::as_tibble(vctrs::vec_rbind(!!!rows))
}

# Flatten a named map (e.g. the permissions object) into one row per key, with
# the map key in a leading `key` column.
flatten_map <- function(map, key_col = "key") {
  if (!length(map)) {
    return(tibble::tibble())
  }
  rows <- Map(
    function(nm, val) {
      flat <- flatten_node(val)
      # The map key is often duplicated by the value's own `key` field; only
      # add it when it isn't already there.
      if (!key_col %in% names(flat)) {
        flat <- c(rlang::set_names(list(nm), key_col), flat)
      }
      flat_to_row(flat)
    },
    names(map),
    map
  )
  tibble::as_tibble(vctrs::vec_rbind(!!!rows))
}
