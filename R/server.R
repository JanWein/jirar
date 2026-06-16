#' Get information about the Jira instance
#'
#' Returns instance metadata, including `deploymenttype` (`Cloud`, `Server` or
#' `DataCenter`), version and base URL.
#'
#' @inheritParams jira_issues
#'
#' @return A one-row tibble of server information.
#' @export
#' @examples
#' \dontrun{
#' jira_connect()
#' jira_server_info()
#' }
jira_server_info <- function(connection = jira_get_connection()) {
  check_connection(connection)
  flat_to_row(flatten_node(jira_get(connection, "serverInfo")))
}

#' Get the currently authenticated user
#'
#' Returns the account that the connection authenticates as. This is the
#' lightest possible call and is used by [jira_connect()] to verify
#' credentials. On Jira Cloud the user is identified by `accountid`; on Server /
#' Data Center by `name` (username).
#'
#' @inheritParams jira_issues
#'
#' @return A one-row tibble describing the current user.
#' @export
#' @examples
#' \dontrun{
#' jira_connect()
#' jira_myself()
#' }
jira_myself <- function(connection = jira_get_connection()) {
  check_connection(connection)
  flat_to_row(flatten_node(jira_get(connection, "myself")))
}
