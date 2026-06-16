#' Retrieve Jira dashboards
#'
#' Returns the dashboards visible to the authenticated user as a tibble.
#' Pagination is handled automatically.
#'
#' @param filter Optional filter: `"my"` for dashboards you own or
#'   `"favourite"` for your favourites. `NULL` (the default) returns all visible
#'   dashboards.
#' @param max_results Maximum number of dashboards to return. Defaults to `Inf`.
#' @inheritParams jira_issues
#'
#' @return A tibble of dashboards, one row per dashboard.
#' @export
#' @examples
#' \dontrun{
#' jira_connect()
#' jira_dashboards()
#' jira_dashboards(filter = "favourite")
#' }
jira_dashboards <- function(filter = NULL,
                            max_results = Inf,
                            connection = jira_get_connection()) {
  check_connection(connection)
  if (!is.null(filter)) {
    filter <- rlang::arg_match0(filter, c("my", "favourite"))
  }
  values <- paginate_named(
    connection,
    "dashboard",
    key = "dashboards",
    query = drop_null(list(filter = filter)),
    max_results = max_results
  )
  flatten_records(values)
}
