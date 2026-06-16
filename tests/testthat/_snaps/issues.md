# jira_issues validates jql and field sentinels

    Code
      jira_issues(123, connection = conn)
    Condition
      Error in `jira_issues()`:
      ! `jql` must be a single string, or `NULL` for all issues.

---

    Code
      jira_issues("project = ABC", fields = "*everything", connection = conn)
    Condition
      Error in `jira_issues()`:
      ! Invalid field sentinel: "*everything".
      i Field sentinels must be "*all" or "*navigable".

