#' Retrieve all Jira permissions
#'
#' Returns the catalogue of permissions the Jira instance knows about (global
#' and project permissions), one row per permission.
#'
#' @inheritParams jira_issues
#'
#' @return A tibble of permissions.
#' @export
#' @examples
#' \dontrun{
#' jira_connect()
#' jira_permissions()
#' }
jira_permissions <- function(connection = jira_get_connection()) {
  check_connection(connection)
  resp <- jira_get(connection, "permissions")
  flatten_map(resp$permissions)
}

#' Check the current user's permissions
#'
#' Returns, for each requested permission, whether the authenticated user holds
#' it (optionally within a project or issue context). On Jira Cloud the
#' `permissions` argument is required by the API; if omitted, jirar fills it with
#' the full permission catalogue from [jira_permissions()].
#'
#' @param permissions Character vector of permission keys to check, e.g.
#'   `c("BROWSE_PROJECTS", "EDIT_ISSUES")`. Required on Jira Cloud: if `NULL`,
#'   jirar makes an extra call to [jira_permissions()] to fetch the full
#'   catalogue, so passing the specific keys you need is more efficient. On Jira
#'   Server / Data Center this is not auto-filled.
#' @param project_key Optional project key to scope the check to. Mutually
#'   exclusive with `issue_key`.
#' @param issue_key Optional issue key to scope the check to. Mutually exclusive
#'   with `project_key`.
#' @inheritParams jira_issues
#'
#' @return A tibble of permissions with a `havepermission` column.
#' @export
#' @examples
#' \dontrun{
#' jira_connect()
#' jira_my_permissions(c("BROWSE_PROJECTS", "CREATE_ISSUES"))
#' jira_my_permissions("EDIT_ISSUES", project_key = "ABC")
#' }
jira_my_permissions <- function(permissions = NULL,
                                project_key = NULL,
                                issue_key = NULL,
                                connection = jira_get_connection()) {
  check_connection(connection)
  if (!is.null(project_key) && !is.null(issue_key)) {
    cli::cli_abort("Only one of {.arg project_key} or {.arg issue_key} may be supplied.")
  }

  if (connection$deployment == "cloud" && is.null(permissions)) {
    permissions <- names(jira_get(connection, "permissions")$permissions)
  }

  query <- drop_null(list(
    permissions = if (!is.null(permissions)) paste(permissions, collapse = ","),
    projectKey = project_key,
    issueKey = issue_key
  ))
  resp <- jira_get(connection, "mypermissions", query = query)
  flatten_map(resp$permissions)
}
