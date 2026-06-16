test_that("deployment, auth and api version are inferred from the URL", {
  cloud <- jira_connection("https://acme.atlassian.net", user = "a@b.com", token = "t")
  expect_equal(cloud$deployment, "cloud")
  expect_equal(cloud$auth, "basic")
  expect_equal(cloud$api_version, "3")

  server <- jira_connection("https://jira.acme.com", token = "pat")
  expect_equal(server$deployment, "server")
  expect_equal(server$auth, "bearer")
  expect_equal(server$api_version, "2")

  server_basic <- jira_connection("https://jira.acme.com", user = "u", token = "p")
  expect_equal(server_basic$auth, "basic")
})

test_that("trailing slashes are stripped from the URL", {
  conn <- jira_connection("https://acme.atlassian.net/", user = "a@b.com", token = "t")
  expect_equal(conn$url, "https://acme.atlassian.net")
})

test_that("connection details fall back to environment variables", {
  withr::with_envvar(
    c(
      JIRA_URL = "https://acme.atlassian.net",
      JIRA_USER = "env@b.com",
      JIRA_TOKEN = "env-token"
    ),
    {
      conn <- jira_connection()
      expect_equal(conn$user, "env@b.com")
      expect_equal(conn$token, "env-token")
    }
  )
})

test_that("missing url, token, or basic-auth user are reported", {
  withr::local_envvar(c(JIRA_URL = "", JIRA_USER = "", JIRA_TOKEN = ""))
  expect_snapshot(error = TRUE, jira_connection())
  expect_snapshot(error = TRUE, jira_connection("ftp://nope", user = "u", token = "t"))
  expect_snapshot(error = TRUE, jira_connection("https://acme.atlassian.net", token = "t"))
})

test_that("the default connection can be set, fetched and is required", {
  withr::defer(the$connection <- NULL)
  the$connection <- NULL
  expect_snapshot(error = TRUE, jira_get_connection())

  conn <- test_connection("cloud")
  jira_set_connection(conn)
  expect_identical(jira_get_connection(), conn)
})

test_that("jira_connect verifies the connection and registers it", {
  withr::defer(the$connection <- NULL)
  local_jira_mock(list(mock_json(list(accountId = "123", displayName = "Ada"))))
  conn <- jira_connect("https://acme.atlassian.net", user = "a@b.com", token = "t")
  expect_s3_class(conn, "jira_connection")
  expect_identical(jira_get_connection(), conn)
})

test_that("connections print their key details", {
  expect_snapshot(print(test_connection("cloud")))
})
