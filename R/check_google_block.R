#' Check if Google Blocked a Request
#'
#' @param res a \code{response} object from \code{\link[httr]{GET}}
#' @param url the URL originally requested, used in the error message
#'
#' @return \code{TRUE} invisibly if the response does not appear to be
#' blocked, otherwise an error is thrown
#' @noRd
check_google_block = function(res, url = res$url) {
  final_url = res$url
  redirected = grepl("accounts\\.google\\.com|google\\.com/sorry",
                     final_url)
  captcha = FALSE
  if (!redirected) {
    txt = httr::content(res, as = "text", encoding = "UTF-8")
    captcha = grepl("gs_captcha|recaptcha|unusual traffic", txt,
                    ignore.case = TRUE)
  }
  if (redirected || captcha) {
    stop(
      "Google Scholar did not return results for:\n  ", url, "\n",
      "The request was ",
      ifelse(redirected,
             paste0("redirected to a sign-in/block page:\n  ", final_url),
             "answered with a CAPTCHA page"),
      "\nGoogle may require you to be signed in, or may be rate-limiting ",
      "your IP.  Try again later, or export your browser cookies for ",
      "google.com (Netscape cookies.txt format) and pass them through ",
      "`...` as `config`, e.g.\n  gcite_username(author, config = set_cookies_txt('cookies.txt'))",
      call. = FALSE
    )
  }
  invisible(TRUE)
}
