#' Set Cookies from Text file
#'
#' @description Reads a Netscape-format \code{cookies.txt} file (as exported
#' by browser extensions such as "Get cookies.txt") and returns cookies that
#' can be passed to \code{\link[httr]{GET}}, e.g. through the \code{...}
#' argument of \code{\link{gcite_username}}.  This is useful when Google
#' Scholar redirects requests to a sign-in or CAPTCHA page.
#'
#' @param file tab-delimited text file of cookies, to be read in using
#' \code{\link[base]{readLines}}.  Comments should start the line with the pound
#' symbol.  Lines starting with \code{#HttpOnly_} are treated as cookies,
#' not comments.
#' @param pattern regular expression of cookie domains to keep.
#' @note
#' By default, this function keeps cookies whose domain contains
#' \code{"google"}, which includes the sign-in cookies set on
#' \code{.google.com} as well as \code{scholar.google.com} cookies.
#' @return Either \code{NULL} if no domains match \code{pattern},
#' or an object of class \code{request} from \code{\link[httr]{set_cookies}}
#' @importFrom httr set_cookies
#' @export
#' @examples
#' \dontrun{
#' cookies = set_cookies_txt("cookies.txt")
#' gcite_username("David Dowdy", config = cookies)
#' # combine with other httr options using c()
#' ua = httr::user_agent("Mozilla/5.0")
#' gcite_username("David Dowdy", config = c(cookies, ua))
#' }
set_cookies_txt = function(file, pattern = "google") {

  x = readLines(file, warn = FALSE)
  x = trimws(x)
  # Netscape format marks HttpOnly cookies with this prefix
  x = sub("^#HttpOnly_", "", x)
  x = x[ !grepl("^#", x) & nzchar(x)]

  xx = strsplit(
    x, split = "\t")
  n = 7
  f = function(x) {
    x = c(x, rep("", length = max(n - length(x), 0)))
    x[seq_len(n)]
  }
  xx = matrix(unlist(lapply(xx, f)), ncol = n, byrow = TRUE)

  colnames(xx) = c(
    "domain", "flag", "path", "secure",
    "expiration", "name", "value")
  xx = as.data.frame(xx, stringsAsFactors = FALSE)
  xx = xx[ grepl(pattern, tolower(xx$domain)), , drop = FALSE]
  ret = NULL
  if (nrow(xx) > 0) {
    # later entries (more specific domains) override earlier ones
    xx = xx[ !duplicated(xx$name, fromLast = TRUE), , drop = FALSE]
    vals = xx$value
    names(vals) = xx$name
    ret = httr::set_cookies(.cookies = vals)
  }
  return(ret)
}
