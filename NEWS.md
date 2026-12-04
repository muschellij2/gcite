# gcite 0.11.0

* Fixing the `gcite_username` fails with new Google HTML (again).
* Fixing the \link issues with packages.
* `gcite_username` now gives an informative error when Google redirects the
  author search to a sign-in or CAPTCHA page, instead of "No names found".
* Exported `set_cookies_txt`, which now keeps `.google.com` sign-in cookies
  (including `#HttpOnly_` entries), so cookies can be passed through `...`.
* When cookies are passed, requests use a fresh `httr` handle so stale
  signed-out cookies from earlier requests are not also sent.  Pass cookies
  named, e.g. `gcite_username(author, config = set_cookies_txt("cookies.txt"))`.
* `gcite_user_info` paging now stops on a short, empty, or repeated page,
  is capped at 50 pages, waits `sleeptime` between pages, and no longer
  skips paper 101 (off-by-one in `cstart`).

# gcite 0.10.0

* Fixing the `gcite_username` fails with new Google HTML.

# gcite 0.9.3

* Corrected author data if patents, not articles.
* Changed examples to authors with fewer papers for speed of example.

# gcite 0.9.1

* Fixed errors with certain graphs on main page.

# gcite 0.8.1

* New version to CRAN.

* Fixed changes to the Google Scholar page.  

* Added a `NEWS.md` file to track changes to the package.
