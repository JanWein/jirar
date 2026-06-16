#' Retrieve Jira issues with a JQL query
#'
#' Runs a Jira Query Language (JQL) query and returns the matching issues as a
#' tibble, one row per issue. Pagination is handled automatically: token-based
#' (`nextPageToken`) on Jira Cloud and offset-based (`startAt`) on Jira Server /
#' Data Center.
#'
#' On Jira Cloud the search endpoint only returns the issue `id` and `key`
#' unless `fields` are requested explicitly, so always pass the fields you need
#' (or the sentinels `"*all"` / `"*navigable"`). Nested fields are flattened to
#' snake_case columns (e.g. `status_name`, `assignee_displayname`,
#' `components_name`), datetimes are parsed to `POSIXct`, and rich-text
#' (Atlassian Document Format) bodies such as `description` are converted to
#' plain text.
#'
#' Note that array fields (e.g. `components`, `labels`, `fixVersions`) are
#' collapsed to comma-separated strings, which loses the association between an
#' object's sub-fields. For structured access to such fields, use
#' `parse = FALSE` and work with the raw issue list.
#'
#' @param jql A JQL query string, e.g. `"project = ABC AND status = Open"`. Pass
#'   `NULL` (the default) or `""` to retrieve **all** issues visible to the
#'   authenticated user. Beware: on a large instance this can be a lot of
#'   issues, so consider pairing it with `max_results`.
#' @param fields Character vector of fields to retrieve. Use specific field ids
#'   or names (e.g. `c("summary", "status", "assignee")`), or the sentinels
#'   `"*all"` / `"*navigable"`. Defaults to [jira_default_fields()].
#' @param expand Optional character vector of entities to expand, e.g.
#'   `"changelog"` or `"renderedFields"`.
#' @param max_results Maximum number of issues to return across all pages.
#'   Defaults to `Inf` (all matching issues). Use a finite value to cap large
#'   queries.
#' @param page_size Issues requested per page (the Jira `maxResults`
#'   parameter). Defaults to 100 on Cloud and 50 on Server / Data Center. The
#'   server may return fewer; jirar keeps paging regardless.
#' @param parse If `TRUE` (the default), return a flattened tibble. If `FALSE`,
#'   return the raw list of issue objects as parsed from JSON.
#' @param connection A `jira_connection`. Defaults to the session connection
#'   registered with [jira_connect()].
#'
#' @return A tibble with one row per issue. Always includes `issue_id` and
#'   `key`; the remaining columns depend on `fields` and are named after the
#'   (possibly nested) field, e.g. `summary`, `status_name`,
#'   `assignee_displayname`. Returns the raw list when `parse = FALSE`.
#' @export
#' @examples
#' \dontrun{
#' jira_connect()
#'
#' # All issues you can see (no JQL needed)
#' jira_issues()
#' jira_issues(max_results = 200)
#'
#' # Or filter with JQL
#' jira_issues("project = ABC AND statusCategory != Done")
#' jira_issues(
#'   "assignee = currentUser() ORDER BY updated DESC",
#'   fields = c("summary", "status", "updated"),
#'   max_results = 100
#' )
#' }
jira_issues <- function(jql = NULL,
                        fields = jira_default_fields(),
                        expand = NULL,
                        max_results = Inf,
                        page_size = NULL,
                        parse = TRUE,
                        connection = jira_get_connection()) {
  check_connection(connection)
  jql <- jql %||% ""
  check_jql(jql)
  fields <- as.character(fields)
  sentinels <- fields[startsWith(fields, "*")]
  bad <- setdiff(sentinels, c("*all", "*navigable"))
  if (length(bad)) {
    cli::cli_abort(c(
      "Invalid field sentinel{?s}: {.val {bad}}.",
      i = "Field sentinels must be {.val *all} or {.val *navigable}."
    ))
  }

  issues <- switch(connection$deployment,
    cloud = paginate_jql(
      connection, jql, fields, expand,
      page_size = page_size %||% 100L, max_results = max_results
    ),
    server = paginate_search(
      connection, jql, fields, expand,
      page_size = page_size %||% 50L, max_results = max_results
    )
  )

  if (!parse) {
    return(issues)
  }
  flatten_issues(issues)
}

#' Count the issues matching a JQL query
#'
#' Returns the number of issues matching a JQL query without retrieving them. On
#' Jira Cloud this uses the approximate-count endpoint (the result is an
#' estimate for large result sets); on Jira Server / Data Center it returns the
#' exact `total`.
#'
#' @inheritParams jira_issues
#'
#' @return A single integer count.
#' @export
#' @examples
#' \dontrun{
#' jira_count_issues("project = ABC AND created >= -7d")
#' }
jira_count_issues <- function(jql = NULL, connection = jira_get_connection()) {
  check_connection(connection)
  jql <- jql %||% ""
  check_jql(jql)

  if (connection$deployment == "cloud") {
    resp <- jira_post(connection, c("search", "approximate-count"), body = list(jql = jql))
    as.integer(resp$count %||% NA_integer_)
  } else {
    resp <- jira_post(connection, "search", body = list(jql = jql, maxResults = 0L))
    as.integer(resp$total %||% NA_integer_)
  }
}

check_jql <- function(jql, call = rlang::caller_env()) {
  if (!rlang::is_string(jql)) {
    cli::cli_abort(
      "{.arg jql} must be a single string, or {.code NULL} for all issues.",
      call = call
    )
  }
  invisible(jql)
}
