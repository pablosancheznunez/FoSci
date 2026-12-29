#' Examine one article
#'
#' Runs on the text of a single article everything that a text allows: phrases
#' left by chatbots, tortured phrases, p-values that do not match their test,
#' identifiers that cannot exist and declarations that are missing.
#'
#' The means, standard deviations, percentages, images and baseline tables
#' have their own functions, because a program cannot tell reliably from the
#' text which numbers go together: see [fs_checks], [fs_check_images()] and
#' [fs_check_baseline()].
#'
#' @param text The text of the article: a string, or a vector with its
#'   paragraphs. To read a PDF, use for example `pdftools::pdf_text()`.
#' @param title Title of the article.
#' @param id Identifier of the article.
#' @param online Should the web addresses in the text also be visited? See
#'   [fs_check_links()].
#' @return An `fs_signals` data frame with the results of all the checks.
#' @seealso [fs_signals()] for many publications at once.
#' @export
#' @examples
#' text <- c("Certainly! Here is a possible introduction for your topic.",
#'           "We trained a profound neural organization with 120 patients.",
#'           "The groups differed, t(28) = 2.20, p = .001.",
#'           "ORCID: 0000-0002-1825-0098. The authors declare no conflict of interest.")
#' s <- fs_check_article(text, title = "An example")
#' s[s$flagged %in% TRUE, c("signal", "unit_label", "detail")]
fs_check_article <- function(text, title = "Article", id = "article", online = FALSE) {
  check_args()
  if (!is.character(text) || !any(nzchar(trimws(text)) & !is.na(text))) stop("`text` must contain the text of the article.", call. = FALSE)
  text <- paste(utf8(text[!is.na(text)]), collapse = "\n")
  work <- empty_table(corpus_columns$works)[NA_integer_, , drop = FALSE]
  work$work_id <- id
  work$title <- title
  work$full_text <- text
  corpus <- fs_corpus(work)
  ids <- identifiers_in(text)
  parts <- list(fs_signal_ai_text(corpus), fs_signal_tortured_phrases(corpus), fs_signal_trust_markers(corpus),
                fs_check_pvalues(text), fs_check_identifiers(ids$value, if (nrow(ids)) ids$type))
  if (online) parts <- c(parts, list(fs_check_links(fs_extract_links(text))))
  do.call(bind_signals, parts)
}

# ORCID, trial numbers, and ISSN and ISBN announced as such.
identifiers_in <- function(text) {
  patterns <- c(orcid = "\\b[0-9]{4}-[0-9]{4}-[0-9]{4}-[0-9]{3}[0-9X]\\b", nct = "\\bNCT[0-9]+\\b",
                issn = "\\bISSN:? *(\\([a-z]+\\):? *)?\\K[0-9]{4}-[0-9]{3}[0-9X]\\b",
                isbn = "\\bISBN(-1[03])?:? *\\K[0-9][0-9 -]{8,15}[0-9X]\\b")
  found <- lapply(patterns, function(p) unique(regmatches(text, gregexpr(p, text, ignore.case = TRUE, perl = TRUE))[[1]]))
  data.frame(type = rep(names(patterns), lengths(found)), value = as.character(unlist(found)), stringsAsFactors = FALSE)
}
