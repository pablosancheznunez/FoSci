#' Add review dates and full texts
#'
#' `fs_add_review_dates()` asks PubMed for the dates on which works were
#' received and accepted, and adds the columns `received` and `accepted`.
#' `fs_add_full_text()` gets the full text of open access articles from Europe
#' PMC and adds the column `full_text`. They need the columns `pmid` and
#' `pmcid`, which [fs_collect_openalex()] provides. Outside biomedicine few
#' works have them, and not all publishers send the dates.
#'
#' @param corpus An `fs_corpus`.
#' @return The corpus with the new columns, missing where nothing was found.
#' @export
#' @examples
#' \donttest{
#' if (curl::has_internet()) {
#'   w <- fs_simulate(seed = 1)$works[1, ]
#'   w$pmid <- "33301246"
#'   try(fs_add_review_dates(fs_corpus(w))$works[, c("received", "accepted")])
#' }
#' }
fs_add_review_dates <- function(corpus) {
  check_args()
  check_corpus(corpus)
  need_columns(corpus, "works", "pmid")
  pmid <- as.character(corpus$works$pmid)
  ids <- unique(pmid[grepl("^[0-9]+$", pmid)])
  found <- lapply(split(ids, ceiling(seq_along(ids) / 100)), function(chunk) {
    Sys.sleep(0.4)
    parse_pubmed_dates(get_text(paste0("https://eutils.ncbi.nlm.nih.gov/entrez/eutils/efetch.fcgi?db=pubmed&retmode=xml&id=",
                                       paste(chunk, collapse = ","))))
  })
  found <- do.call(rbind, unname(found))
  i <- match(pmid, found$pmid)
  corpus$works$received <- if (is.null(found)) as.Date(NA) else found$received[i]
  corpus$works$accepted <- if (is.null(found)) as.Date(NA) else found$accepted[i]
  corpus
}

parse_pubmed_dates <- function(xml) {
  articles <- strsplit(xml, "<PubmedArticle>", fixed = TRUE)[[1]][-1]
  first <- function(x, pattern) {
    m <- regmatches(x, regexec(pattern, x, perl = TRUE))
    vapply(m, function(v) if (length(v)) v[2] else NA_character_, "")
  }
  date <- function(status) {
    block <- first(articles, paste0("(?s)<PubMedPubDate PubStatus=\"", status, "\">(.*?)</PubMedPubDate>"))
    d <- lapply(c("Year", "Month", "Day"), function(p) as.integer(first(block, paste0("<", p, ">\\s*(\\d+)\\s*<"))))
    as.Date(ifelse(is.na(d[[1]]) | is.na(d[[2]]) | is.na(d[[3]]), NA,
                   sprintf("%04d-%02d-%02d", d[[1]], d[[2]], d[[3]])), format = "%Y-%m-%d")
  }
  data.frame(pmid = first(articles, "<PMID[^>]*>(\\d+)</PMID>"), received = date("received"),
             accepted = date("accepted"), stringsAsFactors = FALSE)
}

#' @rdname fs_add_review_dates
#' @param max_works Maximum number of texts to download, one request each.
#' @export
fs_add_full_text <- function(corpus, max_works = 100) {
  check_args()
  check_corpus(corpus)
  need_columns(corpus, "works", "pmcid")
  id <- sub("^(PMC)?", "PMC", as.character(corpus$works$pmcid))
  i <- which(grepl("^PMC[0-9]+$", id))
  if (length(i) > max_works) {
    warning("Getting ", max_works, " of ", length(i), " texts; raise `max_works` for the others.", call. = FALSE)
    i <- utils::head(i, max_works)
  }
  if (is.null(corpus$works$full_text)) corpus$works$full_text <- rep(NA_character_, nrow(corpus$works))
  failed <- 0L
  for (k in i) {
    Sys.sleep(0.2)
    xml <- tryCatch(get_text(paste0("https://www.ebi.ac.uk/europepmc/webservices/rest/", id[k], "/fullTextXML")),
                    error = function(e) if (grepl("HTTP 404", conditionMessage(e))) NA_character_ else NULL)
    if (is.null(xml)) failed <- failed + 1L else if (!is.na(xml)) corpus$works$full_text[k] <- xml_text(xml)
  }
  if (failed) warning("Europe PMC did not answer for ", failed, " text(s); try them again later.", call. = FALSE)
  corpus
}

# Text of an article in JATS XML, without its reference list.
xml_text <- function(xml) {
  if (is.na(xml)) return(NA_character_)
  xml <- gsub("(?s)<ref-list.*?</ref-list>", " ", xml, perl = TRUE)
  xml <- gsub("</?(italic|bold|sup|sub|xref)[^>]*>", "", xml, perl = TRUE)
  xml <- gsub("<[^>]+>", " ", xml, perl = TRUE)
  for (e in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&#x2212;", "-"), c("&amp;", "&"))) {
    xml <- gsub(e[1], e[2], xml, fixed = TRUE)
  }
  trimws(gsub("\\s+", " ", xml))
}
