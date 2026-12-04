#' @title Getting User Information of papers
#' @description Loops through pages for all information on Google Citations
#' @param user user ID for google Citations
#' @param pagesize Size of pages, max 100, passed to \code{\link{gcite_url}}
#' @param verbose Print diagnostic messages
#' @param secure use https vs. http
#' @param force If passing a URL and there is a failure, should the 
#' program return \code{NULL}, passed to \code{\link{gcite_citation_page}}
#' @param read_citations Should all citation pages be read?
#' @param sleeptime time in seconds between http requests (pages of
#' papers and citation pages), to avoid the Google Scholar rate limit
#' (HTTP 429)
#' @param ... Additional arguments passed to \code{\link[httr]{GET}}
#'
#' @return A list of citations, citation indices, and a 
#' \code{data.frame} of authors, journal, and citations, and a 
#' \code{data.frame} of the links to all paper URLs and the character
#' string of the user name.
#' 
#' @export
#'
#' @examples \dontrun{
#' if (!is_travis() & !is_cran()) {
#' df = gcite_user_info(user = "uERvKpYAAAAJ")
#' }
#' }
gcite_user_info = function(
  user, pagesize = 100, 
  verbose = TRUE, 
  secure = TRUE,
  force = FALSE,
  read_citations = TRUE,
  sleeptime = 0,
  ...) {
  url = paste0("http", ifelse(secure, "s", ""), 
               "://scholar.google.com/citations?user=", user)
  
  #############################################
  # Getting initial URL
  #############################################  
  url = gcite_url(url, pagesize = pagesize, cstart = 0)
  res = gcite_GET(url, ...)
  stop_for_status(res)
  check_google_block(res, url = url)
  doc = httr::content(res)
  
  if (verbose) {
    message("Getting Citation Index table")
  }
  cite_ind = gcite_citation_index(doc)
  
  if (verbose) {
    message("Getting Overall citations over time")
  }  
  # overall_cite = gcite_main_graph(doc)
  overall_cite = gcite_cite_over_time(doc)
  
  if (verbose) {
    message("Getting first set of papers")
  }  
  papers = gcite_papers(doc, ...)
  
  if (verbose) {
    message("Getting rest of papers")
  }  
  #######################
  # looping over papers
  # Stop when a page is short (last page), empty, or only repeats papers
  # already seen, and never request more than max_pages pages, so that
  # an unexpected response cannot loop until Google rate-limits (HTTP 429)
  all_papers = papers
  page_n = NROW(papers)
  cstart = page_n
  max_pages = 50
  n_pages = 1
  # Google returns at most 100 papers per page, so a short first page is all
  if (page_n < min(pagesize, 100)) {
    page_n = 0
  }
  paper_key = function(x) paste(x$title, x$title_link)
  while (page_n > 0 && NROW(papers) >= page_n && n_pages < max_pages) {
    Sys.sleep(sleeptime)
    url = gcite_url(url, pagesize = pagesize, cstart = cstart)
    papers = gcite_papers(url, ...)
    if (NROW(papers) == 0) {
      break
    }
    new_papers = !paper_key(papers) %in% paper_key(all_papers)
    if (!any(new_papers)) {
      break
    }
    all_papers = rbind(all_papers, papers[new_papers, , drop = FALSE])
    cstart = cstart + NROW(papers)
    n_pages = n_pages + 1
  }
  if (n_pages >= max_pages) {
    warning("Stopped after ", max_pages, " pages of papers; ",
            "results may be incomplete")
  }
  
  paper_df = NULL
  if (read_citations) {
    paper_df = gcite_paper_df(
      urls = all_papers$title_link,
      verbose = verbose, 
      force = force, 
      sleeptime = sleeptime,
      ... = ...)
    # if (verbose) {
    #   message("Reading citation pages")
    # }  
    # urls = all_papers$title_link
    # paper_info = pbapply::pblapply(
    #   urls, 
    #   gcite_citation_page,
    #   force = force,
    #   ... = ...)
    # paper_df = data.table::rbindlist(paper_info, fill = TRUE)
    # paper_df = as.data.frame(paper_df)
    # cn = colnames(paper_df)
    # suppressWarnings({
    #   num_cn = as.numeric(cn)
    # })
    # cn = c(cn[is.na(num_cn)], sort(num_cn[ !is.na(num_cn)]))
    # paper_df = paper_df[, cn]
  }
  # paper_df$title =
  L = list(citation_indices = cite_ind,
           overall_citations = overall_cite,
           all_papers = all_papers,
           user = user
  )
  L$paper_df = paper_df
  return(L)
}

