test_that("drop_null removes only NULL entries", {
  expect_equal(drop_null(list(a = 1, b = NULL, c = NA)), list(a = 1, c = NA))
})

test_that("as_json_array always yields a list", {
  expect_null(as_json_array(NULL))
  expect_equal(as_json_array("summary"), list("summary"))
  expect_equal(as_json_array(c("a", "b")), list("a", "b"))
})

test_that("join_name builds snake_case dotted paths", {
  expect_equal(join_name(NULL, "summary"), "summary")
  expect_equal(join_name("status", "statusCategory"), "status_statuscategory")
  expect_equal(join_name("assignee", "displayName"), "assignee_displayname")
  expect_equal(join_name(NULL, "Some Field!"), "some_field")
})

test_that("nzchar_or_null treats empty strings as unset", {
  expect_null(nzchar_or_null(""))
  expect_null(nzchar_or_null(NULL))
  expect_equal(nzchar_or_null("x"), "x")
})
