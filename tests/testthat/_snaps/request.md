# HTTP errors surface Jira's messages with a hint

    Code
      jira_myself(connection = conn)
    Condition
      Error in `jira_get()`:
      ! Jira request failed [404 Not Found].
      x Issue does not exist
      i Resource not found. Check the URL, project key, or issue key.

