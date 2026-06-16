test_that("jira_myself and jira_server_info return one-row tibbles", {
  conn <- test_connection("cloud")

  local_jira_mock(list(mock_json(list(accountId = "abc", displayName = "Ada", active = TRUE))))
  me <- jira_myself(connection = conn)
  expect_equal(nrow(me), 1)
  expect_equal(me$displayname, "Ada")

  local_jira_mock(list(mock_json(list(
    baseUrl = "https://example.atlassian.net",
    version = "1001.0.0",
    deploymentType = "Cloud"
  ))))
  info <- jira_server_info(connection = conn)
  expect_equal(info$deploymenttype, "Cloud")
})

test_that("jira_fields flattens the field array", {
  conn <- test_connection("cloud")
  local_jira_mock(list(mock_json(list(
    list(id = "summary", name = "Summary", custom = FALSE),
    list(id = "customfield_1", name = "Story Points", custom = TRUE)
  ))))
  res <- jira_fields(connection = conn)
  expect_equal(res$id, c("summary", "customfield_1"))
  expect_equal(res$custom, c(FALSE, TRUE))
})

test_that("jira_dashboards pages the named dashboards array", {
  conn <- test_connection("cloud")
  local_jira_mock(list(
    mock_json(list(
      startAt = 0, maxResults = 1, total = 1,
      dashboards = list(list(id = "1", name = "Ops"))
    ))
  ))
  res <- jira_dashboards(connection = conn)
  expect_equal(res$name, "Ops")
})

test_that("jira_my_permissions auto-fills permission keys on Cloud", {
  conn <- test_connection("cloud")
  calls <- local_jira_mock(list(
    mock_json(list(permissions = list(BROWSE_PROJECTS = list(key = "BROWSE_PROJECTS")))),
    mock_json(list(permissions = list(
      BROWSE_PROJECTS = list(key = "BROWSE_PROJECTS", havePermission = TRUE)
    )))
  ))
  res <- jira_my_permissions(connection = conn)
  expect_equal(res$havepermission, TRUE)
  # second call carries the auto-filled permissions query param
  expect_match(calls$reqs[[2]]$url, "permissions=BROWSE_PROJECTS")
})

test_that("jira_dashboards rejects an invalid filter", {
  expect_snapshot(error = TRUE, jira_dashboards(filter = "nope", connection = test_connection()))
})

test_that("jira_my_permissions rejects both project and issue scope", {
  expect_snapshot(
    error = TRUE,
    jira_my_permissions("BROWSE_PROJECTS",
      project_key = "ABC", issue_key = "ABC-1",
      connection = test_connection()
    )
  )
})

test_that("jira_groups searches via the picker when a query is given", {
  conn <- test_connection("cloud")
  calls <- local_jira_mock(list(
    mock_json(list(groups = list(
      list(name = "admins", groupId = "g1"),
      list(name = "admins-eu", groupId = "g2")
    )))
  ))
  res <- jira_groups(query = "admin", connection = conn)
  expect_equal(res$name, c("admins", "admins-eu"))
  expect_match(calls$reqs[[1]]$url, "/groups/picker")
})
