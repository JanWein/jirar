test_that("jira_request targets the versioned REST root with auth", {
  cloud <- jira_request(test_connection("cloud"), c("search", "jql"))
  expect_match(cloud$url, "https://example\\.atlassian\\.net/rest/api/3/search/jql$")
  expect_true(!is.null(cloud$headers$Authorization))

  server <- jira_request(test_connection("server"), "serverInfo")
  expect_match(server$url, "/rest/api/2/serverInfo$")
})

test_that("HTTP errors surface Jira's messages with a hint", {
  conn <- test_connection("cloud")
  local_jira_mock(list(
    mock_json(list(errorMessages = list("Issue does not exist")), status = 404L)
  ))
  expect_snapshot(error = TRUE, jira_myself(connection = conn))
})

test_that("transient status codes are classified for retry", {
  expect_true(jira_is_transient(mock_json(list(), status = 429L)))
  expect_true(jira_is_transient(mock_json(list(), status = 503L)))
  expect_false(jira_is_transient(mock_json(list(), status = 404L)))
})
