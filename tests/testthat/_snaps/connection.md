# missing url, token, or basic-auth user are reported

    Code
      jira_connection()
    Condition
      Error in `jira_connection()`:
      ! No Jira `url` supplied.
      i Pass `url` or set the `JIRA_URL` environment variable.

---

    Code
      jira_connection("ftp://nope", user = "u", token = "t")
    Condition
      Error in `jira_connection()`:
      ! `url` must be a full URL starting with "http://" or "https://".
      x You supplied "ftp://nope".

---

    Code
      jira_connection("https://acme.atlassian.net", token = "t")
    Condition
      Error in `jira_connection()`:
      ! Basic authentication requires a `user`.
      i For Jira Cloud, `user` is your account email.

# the default connection can be set, fetched and is required

    Code
      jira_get_connection()
    Condition
      Error in `jira_get_connection()`:
      ! No default Jira connection is set.
      i Call `jira_connect()` first, or pass `connection` explicitly.
      i Or register an existing connection with `jira_set_connection()`.

# connections print their key details

    Code
      print(test_connection("cloud"))
    Message
      <jira_connection>
      * url: <https://example.atlassian.net>
      * deployment: "cloud" (REST API v3)
      * auth: "basic" as me@example.com

