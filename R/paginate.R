# Pagination engines ----------------------------------------------------------

# The number of records to request for the next page: the page size, but never
# more than we still need when max_results is finite (so the final request does
# not over-fetch).
page_limit <- function(page_size, max_results, have) {
  if (is.finite(max_results)) {
    max(1L, min(page_size, max_results - have))
  } else {
    page_size
  }
}

# Jira Cloud enhanced search: token-based pagination via /rest/api/3/search/jql.
# There is no `total`; we loop on `nextPageToken` until `isLast` is TRUE.
# Note: on v3 `expand` is a comma-separated string (on v2 it is an array; see
# paginate_search), and `fields` must be a JSON array even when length one.
paginate_jql <- function(connection, jql, fields, expand = NULL,
                         page_size = 100L, max_results = Inf) {
  issues <- list()
  token <- NULL
  repeat {
    body <- list(
      jql = jql,
      fields = as_json_array(fields),
      expand = if (!is.null(expand)) paste(expand, collapse = ","),
      maxResults = page_limit(page_size, max_results, length(issues)),
      nextPageToken = token
    )
    resp <- jira_post(connection, c("search", "jql"), body = body)
    issues <- c(issues, resp$issues %||% list())
    token <- resp$nextPageToken
    if (isTRUE(resp$isLast) || is.null(token) || length(issues) >= max_results) {
      break
    }
  }
  truncate_list(issues, max_results)
}

# Jira Server / Data Center: classic offset pagination via /rest/api/2/search.
# Note: on v2 the search request body takes `expand` as an array (unlike v3's
# comma-separated string), so it is serialised with as_json_array().
paginate_search <- function(connection, jql, fields, expand = NULL,
                            page_size = 50L, max_results = Inf) {
  issues <- list()
  start <- 0L
  repeat {
    body <- list(
      jql = jql,
      fields = as_json_array(fields),
      expand = as_json_array(expand),
      startAt = start,
      maxResults = page_limit(page_size, max_results, length(issues))
    )
    resp <- jira_post(connection, "search", body = body)
    batch <- resp$issues %||% list()
    issues <- c(issues, batch)
    total <- resp$total %||% length(issues)
    start <- start + length(batch)
    if (length(batch) == 0L || start >= total || length(issues) >= max_results) {
      break
    }
  }
  truncate_list(issues, max_results)
}

# "PageBean" offset pagination (values[] + isLast): /project/search, /group/bulk.
paginate_pagebean <- function(connection, path, query = list(),
                              page_size = 50L, max_results = Inf) {
  values <- list()
  start <- 0L
  repeat {
    page_query <- c(query, list(
      startAt = start,
      maxResults = page_limit(page_size, max_results, length(values))
    ))
    resp <- jira_get(connection, path, query = page_query)
    batch <- resp$values %||% list()
    values <- c(values, batch)
    start <- start + length(batch)
    done <- isTRUE(resp$isLast) ||
      length(batch) == 0L ||
      (!is.null(resp$total) && start >= resp$total) ||
      length(values) >= max_results
    if (done) {
      break
    }
  }
  truncate_list(values, max_results)
}

# Offset pagination where the page array has a custom name (e.g. /dashboard
# returns `dashboards` rather than `values`, and has no `isLast`).
paginate_named <- function(connection, path, key, query = list(),
                           page_size = 50L, max_results = Inf) {
  out <- list()
  start <- 0L
  repeat {
    page_query <- c(query, list(
      startAt = start,
      maxResults = page_limit(page_size, max_results, length(out))
    ))
    resp <- jira_get(connection, path, query = page_query)
    batch <- resp[[key]] %||% list()
    out <- c(out, batch)
    total <- resp$total %||% length(out)
    start <- start + length(batch)
    if (length(batch) == 0L || start >= total || length(out) >= max_results) {
      break
    }
  }
  truncate_list(out, max_results)
}

truncate_list <- function(x, max_results) {
  if (is.finite(max_results) && length(x) > max_results) {
    x <- x[seq_len(max_results)]
  }
  x
}
