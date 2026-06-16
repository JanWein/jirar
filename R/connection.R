# Holds the registered default connection for the session.
the <- new.env(parent = emptyenv())

#' Create a connection to a Jira instance
#'
#' `jira_connection()` builds (but does not verify) a connection object that
#' describes how to reach a Jira instance and how to authenticate. Most users
#' should call [jira_connect()] instead, which additionally verifies the
#' credentials and registers the connection as the session default.
#'
#' Authentication differs by deployment:
#'
#' * **Jira Cloud** (`*.atlassian.net`) uses HTTP basic authentication with your
#'   account email as `user` and an API token as `token`. Create a token at
#'   <https://id.atlassian.com/manage-profile/security/api-tokens>.
#' * **Jira Server / Data Center** uses a Personal Access Token sent as a bearer
#'   token (supply `token` and leave `user` empty), or basic authentication with
#'   a username and password (supply both `user` and `token`).
#'
#' Any argument left as `NULL` falls back to an environment variable:
#' `JIRA_URL`, `JIRA_USER` and `JIRA_TOKEN`.
#'
#' @param url Base URL of the Jira instance, e.g.
#'   `"https://your-domain.atlassian.net"`. Defaults to the `JIRA_URL`
#'   environment variable.
#' @param user Account email (Cloud) or username (Server/Data Center basic
#'   auth). Leave `NULL` for Server/Data Center Personal Access Token auth.
#'   Defaults to the `JIRA_USER` environment variable.
#' @param token API token (Cloud), Personal Access Token, or password (Server
#'   basic auth). Defaults to the `JIRA_TOKEN` environment variable.
#' @param deployment One of `"auto"`, `"cloud"` or `"server"`. With `"auto"`
#'   (the default), the deployment is inferred from `url` (a host ending in
#'   `.atlassian.net` is treated as Cloud, everything else as Server / Data
#'   Center). The deployment selects the REST API version (v3 for Cloud, v2 for
#'   Server) and the issue-search pagination strategy.
#' @param auth One of `"auto"`, `"basic"` or `"bearer"`. With `"auto"`, basic
#'   auth is used for Cloud and for Server when `user` is supplied; bearer (PAT)
#'   auth is used for Server when `user` is empty.
#' @param api_version REST API version as a string. Defaults to `"3"` for Cloud
#'   and `"2"` for Server / Data Center.
#'
#' @return A `jira_connection` object.
#' @export
#' @examples
#' conn <- jira_connection(
#'   url = "https://example.atlassian.net",
#'   user = "me@example.com",
#'   token = "secret-api-token"
#' )
#' conn
jira_connection <- function(url = NULL,
                            user = NULL,
                            token = NULL,
                            deployment = c("auto", "cloud", "server"),
                            auth = c("auto", "basic", "bearer"),
                            api_version = NULL) {
  deployment <- rlang::arg_match(deployment)
  auth <- rlang::arg_match(auth)

  url <- nzchar_or_null(url) %||% nzchar_or_null(Sys.getenv("JIRA_URL"))
  user <- nzchar_or_null(user) %||% nzchar_or_null(Sys.getenv("JIRA_USER"))
  token <- nzchar_or_null(token) %||% nzchar_or_null(Sys.getenv("JIRA_TOKEN"))

  if (is.null(url)) {
    cli::cli_abort(c(
      "No Jira {.arg url} supplied.",
      i = "Pass {.arg url} or set the {.envvar JIRA_URL} environment variable."
    ))
  }
  if (!grepl("^https?://", url)) {
    cli::cli_abort(c(
      "{.arg url} must be a full URL starting with {.val http://} or {.val https://}.",
      x = "You supplied {.val {url}}."
    ))
  }
  url <- sub("/+$", "", url)

  if (deployment == "auto") {
    deployment <- if (grepl("\\.atlassian\\.net", url, ignore.case = TRUE)) {
      "cloud"
    } else {
      "server"
    }
  }

  if (auth == "auto") {
    auth <- if (deployment == "cloud" || !is.null(user)) "basic" else "bearer"
  }

  if (is.null(token)) {
    cli::cli_abort(c(
      "No Jira {.arg token} supplied.",
      i = "Pass {.arg token} or set the {.envvar JIRA_TOKEN} environment variable."
    ))
  }
  if (auth == "basic" && is.null(user)) {
    cli::cli_abort(c(
      "Basic authentication requires a {.arg user}.",
      i = if (deployment == "cloud") {
        "For Jira Cloud, {.arg user} is your account email."
      } else {
        "Pass {.arg user}, or omit it to use Personal Access Token (bearer) auth."
      }
    ))
  }

  api_version <- api_version %||% if (deployment == "cloud") "3" else "2"

  structure(
    list(
      url = url,
      user = user,
      token = token,
      deployment = deployment,
      auth = auth,
      api_version = as.character(api_version)
    ),
    class = "jira_connection"
  )
}

#' Connect to Jira and register the default connection
#'
#' `jira_connect()` creates a [jira_connection()], verifies it by requesting the
#' current user (unless `check = FALSE`), and stores it as the session default
#' so other `jira_*()` functions can be called without passing `connection`
#' explicitly. This is the modern replacement for `JirAgileR`'s
#' `save_jira_credentials()`.
#'
#' @inheritParams jira_connection
#' @param check If `TRUE` (the default), verify the connection by calling
#'   [jira_myself()]. A failure here usually means the URL or credentials are
#'   wrong.
#' @param set_default If `TRUE` (the default), register the connection as the
#'   session default (see [jira_get_connection()]).
#'
#' @return The `jira_connection`, invisibly.
#' @export
#' @examples
#' \dontrun{
#' # Reads JIRA_URL, JIRA_USER and JIRA_TOKEN from the environment:
#' jira_connect()
#'
#' # Or pass values directly:
#' jira_connect(
#'   url = "https://example.atlassian.net",
#'   user = "me@example.com",
#'   token = Sys.getenv("MY_TOKEN")
#' )
#' }
jira_connect <- function(url = NULL,
                         user = NULL,
                         token = NULL,
                         deployment = c("auto", "cloud", "server"),
                         check = TRUE,
                         set_default = TRUE) {
  conn <- jira_connection(
    url = url,
    user = user,
    token = token,
    deployment = deployment
  )

  if (check) {
    me <- jira_myself(connection = conn)
    who <- me$displayname %||% me$name %||% me$emailaddress %||% "Jira user"
    cli::cli_alert_success("Connected to {.url {conn$url}} as {.val {who}}.")
  }

  if (set_default) {
    the$connection <- conn
  }

  invisible(conn)
}

#' Get or set the default Jira connection
#'
#' `jira_get_connection()` returns the connection registered by
#' [jira_connect()]; it errors if none has been set. `jira_set_connection()`
#' registers a connection as the session default. These power the
#' `connection = jira_get_connection()` default of the other `jira_*()`
#' functions.
#'
#' @param connection A `jira_connection` created by [jira_connection()] or
#'   [jira_connect()].
#'
#' @return `jira_get_connection()` returns a `jira_connection`.
#'   `jira_set_connection()` returns the previous default invisibly.
#' @export
jira_get_connection <- function() {
  if (is.null(the$connection)) {
    cli::cli_abort(c(
      "No default Jira connection is set.",
      i = "Call {.fn jira_connect} first, or pass {.arg connection} explicitly.",
      i = "Or register an existing connection with {.fn jira_set_connection}."
    ))
  }
  the$connection
}

#' @rdname jira_get_connection
#' @export
jira_set_connection <- function(connection) {
  check_connection(connection)
  old <- the$connection
  the$connection <- connection
  invisible(old)
}

#' @export
print.jira_connection <- function(x, ...) {
  cli::cli_text("<jira_connection>")
  cli::cli_bullets(c(
    "*" = "url: {.url {x$url}}",
    "*" = "deployment: {.val {x$deployment}} (REST API v{x$api_version})",
    "*" = "auth: {.val {x$auth}}{if (!is.null(x$user)) paste0(' as ', x$user) else ''}"
  ))
  invisible(x)
}

check_connection <- function(connection, arg = rlang::caller_arg(connection), call = rlang::caller_env()) {
  if (!inherits(connection, "jira_connection")) {
    cli::cli_abort(
      "{.arg {arg}} must be a {.cls jira_connection}, not {.obj_type_friendly {connection}}.",
      call = call
    )
  }
  invisible(connection)
}
