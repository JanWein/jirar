test_that("jira_projects pages the PageBean endpoint on Cloud", {
  conn <- test_connection("cloud")
  calls <- local_jira_mock(list(
    mock_json(list(
      startAt = 0, maxResults = 1, total = 2, isLast = FALSE,
      values = list(list(id = "1", key = "ABC", name = "Acme"))
    )),
    mock_json(list(
      startAt = 1, maxResults = 1, total = 2, isLast = TRUE,
      values = list(list(id = "2", key = "XYZ", name = "Xylo"))
    ))
  ))

  res <- jira_projects(connection = conn)
  expect_equal(res$key, c("ABC", "XYZ"))
  expect_match(calls$reqs[[1]]$url, "/rest/api/3/project/search")
})

test_that("jira_projects fetches an array and filters locally on Server", {
  conn <- test_connection("server")
  local_jira_mock(list(
    mock_json(list(
      list(id = "1", key = "ABC", name = "Acme"),
      list(id = "2", key = "XYZ", name = "Xylo")
    ))
  ))

  res <- jira_projects(query = "xyl", connection = conn)
  expect_equal(res$key, "XYZ")
})
