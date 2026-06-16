# Build a mocked JSON httr2 response.
mock_json <- function(body, status = 200L) {
  httr2::response(
    status_code = status,
    headers = list("Content-Type" = "application/json"),
    body = charToRaw(jsonlite::toJSON(body, auto_unbox = TRUE, null = "null", na = "null"))
  )
}

# A connection that performs no network I/O at construction time.
test_connection <- function(deployment = c("cloud", "server")) {
  deployment <- match.arg(deployment)
  jira_connection(
    url = if (deployment == "cloud") {
      "https://example.atlassian.net"
    } else {
      "https://jira.example.com"
    },
    user = "me@example.com",
    token = "secret",
    deployment = deployment
  )
}

# Mock a sequence of responses and record the requests made.
local_jira_mock <- function(responses, env = parent.frame()) {
  calls <- new.env(parent = emptyenv())
  calls$reqs <- list()
  calls$n <- 0L
  httr2::local_mocked_responses(
    function(req) {
      calls$n <- calls$n + 1L
      calls$reqs <- c(calls$reqs, list(req))
      responses[[calls$n]]
    },
    env = env
  )
  calls
}
