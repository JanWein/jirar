test_that("jira_issues follows token pagination on Cloud", {
  conn <- test_connection("cloud")
  calls <- local_jira_mock(list(
    mock_json(list(
      issues = list(list(id = "1", key = "ABC-1", fields = list(summary = "One"))),
      nextPageToken = "tok",
      isLast = FALSE
    )),
    mock_json(list(
      issues = list(list(id = "2", key = "ABC-2", fields = list(summary = "Two"))),
      isLast = TRUE
    ))
  ))

  res <- jira_issues("project = ABC", fields = "summary", connection = conn)

  expect_equal(res$key, c("ABC-1", "ABC-2"))
  expect_equal(res$summary, c("One", "Two"))
  expect_equal(calls$n, 2L)

  # POST to /rest/api/3/search/jql, with the second page carrying the token.
  expect_match(calls$reqs[[1]]$url, "/rest/api/3/search/jql$")
  expect_equal(calls$reqs[[1]]$body$data$nextPageToken, NULL)
  expect_equal(calls$reqs[[2]]$body$data$nextPageToken, "tok")
})

test_that("jira_issues uses offset pagination on Server", {
  conn <- test_connection("server")
  calls <- local_jira_mock(list(
    mock_json(list(
      startAt = 0, maxResults = 1, total = 2,
      issues = list(list(id = "1", key = "S-1", fields = list(summary = "One")))
    )),
    mock_json(list(
      startAt = 1, maxResults = 1, total = 2,
      issues = list(list(id = "2", key = "S-2", fields = list(summary = "Two")))
    ))
  ))

  res <- jira_issues("project = S", fields = "summary", page_size = 1, connection = conn)

  expect_equal(res$key, c("S-1", "S-2"))
  expect_match(calls$reqs[[1]]$url, "/rest/api/2/search$")
  expect_equal(calls$reqs[[2]]$body$data$startAt, 1)
})

test_that("max_results caps results and the per-page request size", {
  conn <- test_connection("cloud")
  calls <- local_jira_mock(list(
    mock_json(list(
      issues = list(
        list(id = "1", key = "ABC-1", fields = list(summary = "One")),
        list(id = "2", key = "ABC-2", fields = list(summary = "Two"))
      ),
      nextPageToken = "tok",
      isLast = FALSE
    ))
  ))
  res <- jira_issues("project = ABC", fields = "summary", max_results = 1, connection = conn)
  expect_equal(nrow(res), 1)
  # The request should not ask for more than we need.
  expect_equal(calls$reqs[[1]]$body$data$maxResults, 1)
})

test_that("jira_count_issues uses approximate-count on Cloud and total on Server", {
  cloud <- test_connection("cloud")
  c1 <- local_jira_mock(list(mock_json(list(count = 42))))
  expect_equal(jira_count_issues("project = ABC", connection = cloud), 42L)
  expect_match(c1$reqs[[1]]$url, "/search/approximate-count$")

  server <- test_connection("server")
  local_jira_mock(list(mock_json(list(total = 7, issues = list()))))
  expect_equal(jira_count_issues("project = S", connection = server), 7L)
})

test_that("jira_issues() with no jql requests all issues", {
  conn <- test_connection("cloud")
  calls <- local_jira_mock(list(
    mock_json(list(
      issues = list(list(id = "1", key = "ABC-1", fields = list(summary = "One"))),
      isLast = TRUE
    ))
  ))
  res <- jira_issues(connection = conn)
  expect_equal(nrow(res), 1)
  expect_equal(calls$reqs[[1]]$body$data$jql, "")
})

test_that("jira_issues validates jql and field sentinels", {
  conn <- test_connection()
  expect_snapshot(error = TRUE, jira_issues(123, connection = conn))
  expect_snapshot(error = TRUE, jira_issues("project = ABC", fields = "*everything", connection = conn))
})
