#' Check that references exist
#'
#' Looks up each reference and flags those that look fabricated: the DOI does
#' not exist, the DOI belongs to a work with another title, or no work with a
#' similar title is found. References invented by chatbots and paper mills fail
#' in these ways.
#'
#' DOIs are checked at doi.org and titles at Crossref, one or two requests per
#' reference. Books, reports, theses and works in some languages are often
#' missing from Crossref: look for every flagged reference by hand before
#' drawing any conclusion.
#'
#' @param references A data frame with columns `doi`, `title` or both, one row
#'   per reference.
#' @param threshold Minimum similarity, from 0 to 1, for two titles to count as
#'   the same.
#' @return An `fs_signals` data frame with one row per reference; `observed`
#'   is the similarity with the title found.
#' @family signals
#' @export
#' @examples
#' \donttest{
#' if (curl::has_internet()) {
#'   try(fs_check_references(data.frame(
#'     doi = c("10.1177/1948550616673876", "10.1177/0000000000000000"),
#'     title = c("The GRIM Test", "A work that does not exist"))))
#' }
#' }
fs_check_references <- function(references, threshold = 0.6) {
  if (!is.data.frame(references) || !any(c("doi", "title") %in% names(references))) {
    stop("`references` needs a column `doi` or `title`.", call. = FALSE)
  }
  n <- nrow(references)
  doi <- if ("doi" %in% names(references)) clean_doi(references$doi) else rep(NA_character_, n)
  title <- if ("title" %in% names(references)) as.character(references$title) else rep(NA_character_, n)
  title[!nzchar(trimws(title))] <- NA_character_
  checks <- lapply(seq_len(n), function(i) check_reference(doi[i], title[i], threshold))
  get <- function(what) vapply(checks, function(k) k[[what]], checks[[1]][[what]])
  if (!n) return(signal_frame("references", "1.0.0", character(), character()))
  signal_frame(
    "references", "1.0.0", "reference", sprintf("reference %03d", seq_len(n)), ifelse(is.na(title), doi, title),
    observed = get("similarity"), statistic = get("similarity"), n = 1L, flagged = get("flagged"),
    detail = get("detail"),
    alternatives = c("Books, reports, theses and older or regional works are often not in Crossref.",
                     "Typing errors in the DOI or the title, and titles given in translation.",
                     "The search service may have failed to find an existing work.")
  )
}

check_reference <- function(doi, title, threshold) {
  answer <- function(flagged, detail, similarity = NA_real_) {
    list(flagged = flagged, detail = detail, similarity = as.numeric(similarity))
  }
  lookup <- function(url) {
    Sys.sleep(0.1)
    tryCatch(get_json(url), error = function(e) if (grepl("HTTP 404", conditionMessage(e))) NULL else stop(e))
  }
  if (is.na(doi) && is.na(title)) return(answer(NA, "neither DOI nor title"))
  if (!is.na(doi)) {
    path <- utils::URLencode(doi, reserved = TRUE)
    if (is.null(lookup(paste0("https://doi.org/api/handles/", path)))) return(answer(TRUE, "the DOI does not exist"))
    if (is.na(title)) return(answer(FALSE, "the DOI exists"))
    work <- lookup(paste0("https://api.crossref.org/works/", path))$message
    if (is.null(work) || !length(work$title)) return(answer(NA, "the DOI exists; its title could not be checked"))
    s <- title_similarity(title, work)
    if (s >= threshold) return(answer(FALSE, "the DOI exists and the title matches", s))
    return(answer(TRUE, paste0("the DOI belongs to \"", work$title[[1]], "\""), s))
  }
  found <- lookup(paste0("https://api.crossref.org/works?rows=5&select=DOI,title,subtitle&query.bibliographic=",
                         utils::URLencode(title, reserved = TRUE)))$message$items
  found <- Filter(function(w) length(w$title) > 0, found)
  if (!length(found)) return(answer(TRUE, "no similar title found"))
  s <- vapply(found, function(w) title_similarity(title, w), 0)
  best <- found[[which.max(s)]]
  if (max(s) >= threshold) return(answer(FALSE, paste0("found as ", best$DOI), max(s)))
  answer(TRUE, paste0("no similar title found; the closest is \"", best$title[[1]], "\""), max(s))
}

# Similarity with the title of a Crossref record, with or without subtitle.
title_similarity <- function(title, work) {
  bigrams <- function(x) {
    x <- gsub(" ", "", plain_text(x), fixed = TRUE)
    if (nchar(x) < 2) return(x)
    unique(substring(x, 1:(nchar(x) - 1), 2:nchar(x)))
  }
  a <- bigrams(title)
  main <- work$title[[1]]
  options <- c(main, if (length(work$subtitle)) paste(main, work$subtitle[[1]]))
  max(vapply(options, function(o) {
    b <- bigrams(o)
    2 * length(intersect(a, b)) / (length(a) + length(b))
  }, 0))
}
