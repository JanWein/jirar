#' Retrieve Jira groups
#'
#' Returns Jira groups as a tibble. The endpoint used depends on the deployment
#' and whether `query` is supplied:
#'
#' * **Jira Cloud, `query = NULL`**: all groups are listed via the paginated
#'   bulk endpoint (`group/bulk`), honouring `max_results`.
#' * **Jira Cloud with a `query`, or any Jira Server / Data Center call**: a
#'   name search is performed via the group picker (`groups/picker`), which the
#'   API caps at 1000 results.
#'
#' @param query Optional substring to search group names for. Note that on
#'   Cloud, passing `query` (even `""`) switches from the unlimited bulk listing
#'   to the capped picker search.
#' @param max_results Maximum number of groups to return. Defaults to `Inf`. For
#'   picker searches the result is additionally capped at 1000 by the API.
#' @inheritParams jira_issues
#'
#' @return A tibble of groups, one row per group.
#' @export
#' @examples
#' \dontrun{
#' jira_connect()
#' jira_groups()
#' jira_groups(query = "admin")
#' }
jira_groups <- function(query = NULL,
                        max_results = Inf,
                        connection = jira_get_connection()) {
  check_connection(connection)

  if (connection$deployment == "cloud" && is.null(query)) {
    values <- paginate_pagebean(
      connection,
      c("group", "bulk"),
      max_results = max_results
    )
    return(flatten_records(values))
  }

  cap <- if (is.finite(max_results)) min(max_results, 1000L) else 1000L
  resp <- jira_get(
    connection,
    c("groups", "picker"),
    query = drop_null(list(query = query, maxResults = cap))
  )
  flatten_records(resp$groups %||% list())
}
