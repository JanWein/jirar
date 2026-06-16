#' Retrieve the fields defined on a Jira instance
#'
#' Returns all system and custom fields, including the mapping between custom
#' field ids (e.g. `customfield_10010`) and their human-readable names and JQL
#' clause names. Useful for discovering field ids to pass to [jira_issues()].
#'
#' @inheritParams jira_issues
#'
#' @return A tibble of fields, one row per field.
#' @export
#' @examples
#' \dontrun{
#' jira_connect()
#' jira_fields()
#' }
jira_fields <- function(connection = jira_get_connection()) {
  check_connection(connection)
  flatten_records(jira_get(connection, "field"))
}

#' Default and supported JQL fields
#'
#' `jira_default_fields()` returns the fields requested by [jira_issues()] when
#' none are supplied: a compact, broadly useful set. `jira_supported_fields()`
#' returns the set of well-known system fields that flatten cleanly into
#' columns, mirroring the fields supported by the JirAgileR package.
#'
#' @return A character vector of field names.
#' @export
#' @examples
#' jira_default_fields()
#' jira_supported_fields()
jira_default_fields <- function() {
  c(
    "summary", "status", "assignee", "reporter", "priority", "issuetype",
    "resolution", "created", "updated", "labels", "components", "project"
  )
}

#' @rdname jira_default_fields
#' @export
jira_supported_fields <- function() {
  c(
    "summary", "description", "created", "updated", "issuetype", "creator",
    "priority", "project", "reporter", "status", "labels", "assignee",
    "fixVersions", "lastViewed", "resolution", "resolutiondate", "duedate",
    "votes", "environment", "comment", "components", "issuelinks", "versions",
    "timespent", "workratio", "progress", "aggregateprogress", "watches",
    "aggregatetimespent", "aggregatetimeestimate", "timeestimate", "parent"
  )
}
