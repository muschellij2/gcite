#' GET a Google Scholar page
#'
#' Wrapper around \code{\link[httr]{GET}}.  If cookies are passed (from
#' \code{\link{set_cookies_txt}}, \code{\link[httr]{set_cookies}}, or a
#' \code{Cookie} header) and no \code{handle} is given, a fresh handle is used
#' so that cookies stored from earlier signed-out requests to the same host
#' are not sent alongside them, which makes Google redirect to sign-in.
#' @param url URL to get
#' @param ... arguments passed to \code{\link[httr]{GET}}
#' @return A \code{response} object
#' @noRd
gcite_GET = function(url, ...) {
  args = list(...)
  has_cookie = function(x) {
    inherits(x, "request") &&
      (!is.null(x$options$cookie) ||
         any(tolower(names(x$headers)) == "cookie"))
  }
  passes_cookies = any(vapply(args, has_cookie, logical(1)))
  if (passes_cookies && !"handle" %in% names(args)) {
    return(httr::GET(url = url, ..., handle = httr::handle("")))
  }
  httr::GET(url = url, ...)
}
