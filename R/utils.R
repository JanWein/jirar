# Internal helpers ------------------------------------------------------------

# Drop NULL elements of a list (used to build request bodies / query strings).
drop_null <- function(x) {
  x[!vapply(x, is.null, logical(1))]
}

# TRUE for a length-1 atomic value.
is_scalar_atomic <- function(x) {
  is.atomic(x) && length(x) == 1L
}

# Turn a non-empty string into itself, everything else into NULL. Useful for
# treating "" from Sys.getenv() as "unset".
nzchar_or_null <- function(x) {
  if (is.null(x) || length(x) != 1L || is.na(x) || !nzchar(x)) NULL else x
}

# Normalise a field/expand argument into a list so jsonlite serialises it as a
# JSON array even when it has length one (auto_unbox would otherwise collapse a
# length-1 vector to a scalar).
as_json_array <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  as.list(as.character(x))
}

# Build a snake_case column name from a path prefix and a key.
join_name <- function(prefix, key) {
  key <- tolower(gsub("[^[:alnum:]]+", "_", key))
  key <- gsub("^_+|_+$", "", key)
  if (is.null(prefix) || !nzchar(prefix)) key else paste0(prefix, "_", key)
}
