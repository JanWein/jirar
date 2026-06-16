test_that("flatten_node flattens nested objects with snake_case paths", {
  node <- list(
    summary = "Hello",
    status = list(name = "Open", statusCategory = list(name = "To Do")),
    assignee = list(displayName = "Ada", emailAddress = "ada@x.com")
  )
  flat <- flatten_node(node)
  expect_equal(flat$summary, "Hello")
  expect_equal(flat$status_name, "Open")
  expect_equal(flat$status_statuscategory_name, "To Do")
  expect_equal(flat$assignee_displayname, "Ada")
  expect_equal(flat$assignee_emailaddress, "ada@x.com")
})

test_that("flatten_node collapses scalar and object arrays", {
  flat <- flatten_node(list(
    labels = list("a", "b", "c"),
    components = list(list(name = "api", id = "1"), list(name = "ui", id = "2"))
  ))
  expect_equal(flat$labels, "a, b, c")
  expect_equal(flat$components_name, "api, ui")
  expect_equal(flat$components_id, "1, 2")
})

test_that("adf_to_text extracts plain text from an ADF body", {
  adf <- list(
    type = "doc",
    version = 1,
    content = list(
      list(type = "paragraph", content = list(list(type = "text", text = "Line one"))),
      list(type = "paragraph", content = list(list(type = "text", text = "Line two")))
    )
  )
  expect_true(is_adf(adf))
  expect_equal(adf_to_text(adf), "Line one\nLine two\n")

  flat <- flatten_node(list(description = adf))
  expect_equal(flat$description, "Line one\nLine two\n")
})

test_that("ISO 8601 datetimes are parsed to POSIXct", {
  flat <- parse_dates(list(created = "2024-01-15T13:45:30.000+0100"))
  expect_s3_class(flat$created, "POSIXct")
  expect_equal(
    format(flat$created, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
    "2024-01-15 12:45:30"
  )

  colon <- parse_jira_datetime("2024-01-15T13:45:30.000+01:00")
  expect_equal(format(colon, "%H:%M", tz = "UTC"), "12:45")
})

test_that("flatten_issues returns one tidy row per issue and fills gaps", {
  issues <- list(
    list(id = "1", key = "ABC-1", fields = list(
      summary = "First", status = list(name = "Open")
    )),
    list(id = "2", key = "ABC-2", fields = list(
      summary = "Second", assignee = list(displayName = "Ada")
    ))
  )
  res <- flatten_issues(issues)
  expect_s3_class(res, "tbl_df")
  expect_equal(nrow(res), 2)
  expect_equal(res$key, c("ABC-1", "ABC-2"))
  expect_equal(res$status_name, c("Open", NA))
  expect_equal(res$assignee_displayname, c(NA, "Ada"))
})

test_that("flatten_map keys rows by the map name", {
  map <- list(
    BROWSE_PROJECTS = list(key = "BROWSE_PROJECTS", havePermission = TRUE),
    EDIT_ISSUES = list(key = "EDIT_ISSUES", havePermission = FALSE)
  )
  res <- flatten_map(map)
  expect_equal(res$key, c("BROWSE_PROJECTS", "EDIT_ISSUES"))
  expect_equal(res$havepermission, c(TRUE, FALSE))
})

test_that("empty inputs yield empty tibbles", {
  expect_equal(nrow(flatten_issues(list())), 0)
  expect_equal(nrow(flatten_records(list())), 0)
})
