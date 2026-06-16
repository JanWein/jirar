# Low-level HTTP layer (httr2) ------------------------------------------------

# Build an httr2 request for `path` (a character vector of path segments, or a
# single string) against the connection's REST API root, with auth, headers,
# retries and a descriptive user agent applied.
jira_request <- function(connection, path, api = connection$api_version) {
  check_connection(connection)
  segments <- c("rest", "api", api, path)
  path_str <- paste(segments, collapse = "/")

  req <- httr2::request(connection$url)
  req <- httr2::req_url_path_append(req, path_str)
  req <- httr2::req_user_agent(req, "jirar (https://github.com/)")
  req <- httr2::req_headers(req, Accept = "application/json")
  req <- switch(connection$auth,
    basic = httr2::req_auth_basic(req, connection$user, connection$token),
    bearer = httr2::req_auth_bearer_token(req, connection$token)
  )
  req <- httr2::req_retry(req, max_tries = 3L, is_transient = jira_is_transient)
  req
}

jira_is_transient <- function(resp) {
  httr2::resp_status(resp) %in% c(429L, 500L, 502L, 503L, 504L)
}

# Perform a GET and return the parsed JSON body.
jira_get <- function(connection, path, query = list(), api = connection$api_version) {
  req <- jira_request(connection, path, api = api)
  query <- drop_null(query)
  if (length(query)) {
    req <- httr2::req_url_query(req, !!!query)
  }
  resp <- jira_perform(req)
  httr2::resp_body_json(resp)
}

# Perform a POST with a JSON body and return the parsed JSON body.
jira_post <- function(connection, path, body = list(), query = list(), api = connection$api_version) {
  req <- jira_request(connection, path, api = api)
  req <- httr2::req_body_json(req, drop_null(body))
  query <- drop_null(query)
  if (length(query)) {
    req <- httr2::req_url_query(req, !!!query)
  }
  resp <- jira_perform(req)
  httr2::resp_body_json(resp)
}

# Perform a request, translating httr2 conditions into informative jirar errors.
jira_perform <- function(req, call = rlang::caller_env()) {
  tryCatch(
    httr2::req_perform(req),
    httr2_http = function(cnd) {
      resp <- cnd$resp
      status <- httr2::resp_status(resp)
      header <- sprintf(
        "Jira request failed [%s %s].",
        status, httr2::resp_status_desc(resp)
      )
      msgs <- jira_error_messages(resp)
      hint <- jira_status_hint(status, resp)
      bullets <- c(header, rlang::set_names(msgs, rep("x", length(msgs))))
      if (!is.null(hint)) {
        bullets <- c(bullets, rlang::set_names(hint, "i"))
      }
      cli::cli_abort(bullets, class = "jirar_http_error", call = call)
    },
    httr2_failure = function(cnd) {
      cli::cli_abort(
        "Could not connect to Jira at {.url {req$url}}.",
        parent = cnd,
        class = "jirar_connect_error",
        call = call
      )
    }
  )
}

# Extract Jira's structured error messages from a response body, if any.
jira_error_messages <- function(resp) {
  body <- tryCatch(httr2::resp_body_json(resp), error = function(e) NULL)
  if (is.null(body)) {
    return(character())
  }
  msgs <- character()
  if (length(body$errorMessages)) {
    msgs <- c(msgs, unlist(body$errorMessages, use.names = FALSE))
  }
  if (length(body$errors)) {
    errs <- body$errors
    msgs <- c(msgs, paste0(names(errs), ": ", unlist(errs, use.names = FALSE)))
  }
  msgs
}

jira_status_hint <- function(status, resp) {
  switch(as.character(status),
    "401" = "Authentication failed. Check the token/password (Cloud tokens expire and must be regenerated).",
    "403" = "Authenticated, but lacking permission or scope for this resource.",
    "404" = "Resource not found. Check the URL, project key, or issue key.",
    "410" = paste(
      "This endpoint has been removed. On Jira Cloud the legacy /search endpoint",
      "was retired; jirar uses /search/jql instead, so make sure the connection",
      "deployment is set to \"cloud\"."
    ),
    "429" = "Rate limited by Jira. jirar retries automatically; try again shortly.",
    NULL
  )
}
