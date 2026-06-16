#' Retrieve Jira projects
#'
#' Returns the projects visible to the authenticated user as a tibble. On Jira
#' Cloud this uses the paginated `project/search` endpoint; on Jira Server /
#' Data Center it uses `project` (a non-paginated array).
#'
#' @param query Optional case-insensitive filter matched against project key and
#'   name. On Jira Cloud this is sent to the server (`project/search`); on Jira
#'   Server / Data Center, where the endpoint returns all projects at once, the
#'   filtering is applied client-side.
#' @param max_results Maximum number of projects to return. Defaults to `Inf`.
#' @inheritParams jira_issues
#'
#' @return A tibble of projects, one row per project.
#' @export
#' @examples
#' \dontrun{
#' jira_connect()
#' jira_projects()
#' jira_projects(query = "platform")
#' }
jira_projects <- function(query = NULL,
                          max_results = Inf,
                          connection = jira_get_connection()) {
  check_connection(connection)

  if (connection$deployment == "cloud") {
    values <- paginate_pagebean(
      connection,
      c("project", "search"),
      query = drop_null(list(query = query)),
      max_results = max_results
    )
  } else {
    values <- jira_get(connection, "project")
    if (!is.null(query) && nzchar(query)) {
      values <- Filter(
        function(p) {
          grepl(query, p$name %||% "", ignore.case = TRUE) ||
            grepl(query, p$key %||% "", ignore.case = TRUE)
        },
        values
      )
    }
    values <- truncate_list(values, max_results)
  }

  flatten_records(values)
}
