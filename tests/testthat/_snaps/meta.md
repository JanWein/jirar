# jira_dashboards rejects an invalid filter

    Code
      jira_dashboards(filter = "nope", connection = test_connection())
    Condition
      Error in `jira_dashboards()`:
      ! `filter` must be one of "my" or "favourite", not "nope".

# jira_my_permissions rejects both project and issue scope

    Code
      jira_my_permissions("BROWSE_PROJECTS", project_key = "ABC", issue_key = "ABC-1",
        connection = test_connection())
    Condition
      Error in `jira_my_permissions()`:
      ! Only one of `project_key` or `issue_key` may be supplied.

