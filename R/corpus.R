corpus_columns <- list(
  works = c("work_id", "doi", "title", "abstract", "year", "type", "source_id", "source_name",
            "publisher", "is_retracted", "cited_by_count"),
  authorships = c("work_id", "author_id", "author_name", "position", "institution_id",
                  "ror", "country_code"),
  references = c("work_id", "cited_id")
)

#' Build a corpus of publications
#'
#' A work is any scholarly record with authors or references: articles,
#' preprints, books, theses, conference papers, datasets or reports. A corpus is
#' three tables: one row per work, one row per authorship
#' (work × author × institution) and one row per reference (work cites work).
#' [fs_normalise_openalex()] builds one from OpenAlex; `fs_corpus()` builds it
#' from your own tables, for example exported from Web of Science, Scopus or
#' Dimensions and mapped to these columns.
#'
#' Required columns:
#' * `works`: `work_id`, `doi`, `title`, `abstract`, `year`, `type`,
#'   `source_id` (journal), `source_name`, `publisher`, `is_retracted`,
#'   `cited_by_count`;
#' * `authorships`: `work_id`, `author_id`, `author_name`, `position`,
#'   `institution_id`, `ror`, `country_code`;
#' * `references`: `work_id`, `cited_id`.
#'
#' Missing values are allowed; missing columns are not. Extra columns are kept,
#' and some signals use them when present:
#' * `works$issn`: [fs_signal_journal_identity()];
#' * `works$received` and `works$accepted` (dates): [fs_signal_review_times()];
#' * `works$full_text`: [fs_signal_trust_markers()], and searched as well by
#'   the signals that look for phrases;
#' * `works$pmid` and `works$pmcid`: [fs_add_review_dates()] and
#'   [fs_add_full_text()];
#' * `authorships$email`: [fs_signal_contacts()];
#' * `authorships$institution_name`: the labels of [fs_signal_institutions()].
#'
#' Identifiers are stored as text, DOIs in lower case and without
#' `https://doi.org/`.
#'
#' @param works,authorships,references Data frames with the columns above.
#' @param provenance A list describing where the data came from (source,
#'   query, retrieved_at); it is carried into reports.
#' @return An object of class `fs_corpus`.
#' @export
#' @examples
#' x <- fs_simulate(seed = 1)
#' x
#' str(unclass(x), max.level = 1)
fs_corpus <- function(works, authorships = NULL, references = NULL, provenance = list()) {
  check_args()
  if (!is.list(provenance)) stop("`provenance` must be a list.", call. = FALSE)
  authorships <- authorships %||% empty_table(corpus_columns$authorships)
  references <- references %||% empty_table(corpus_columns$references)
  tables <- list(works = works, authorships = authorships, references = references)
  for (nm in names(tables)) {
    t <- tables[[nm]]
    if (!is.data.frame(t)) stop("`", nm, "` must be a data frame.", call. = FALSE)
    missing <- setdiff(corpus_columns[[nm]], names(t))
    if (length(missing)) {
      stop("`", nm, "` lacks column(s): ", paste(missing, collapse = ", "), call. = FALSE)
    }
  }
  for (nm in names(tables)) {
    t <- as.data.frame(tables[[nm]])
    text <- vapply(t, function(v) is.character(v) || is.factor(v), NA)
    t[text] <- lapply(t[text], utf8)
    rownames(t) <- NULL
    tables[[nm]] <- t
  }
  ids <- list(works = c("work_id", "source_id"), authorships = c("work_id", "author_id", "institution_id"),
              references = c("work_id", "cited_id"))
  for (nm in names(ids)) for (col in ids[[nm]]) tables[[nm]][[col]] <- id_text(tables[[nm]][[col]])
  works <- tables$works
  works$doi <- clean_doi(works$doi)
  if (anyNA(works$work_id)) stop("`works$work_id` has missing values.", call. = FALSE)
  if (anyDuplicated(works$work_id)) stop("`works$work_id` must be unique.", call. = FALSE)
  works$is_retracted <- as.logical(works$is_retracted)
  works$year <- as.integer(works$year)
  tables$works <- works
  structure(c(tables, list(provenance = provenance)), class = "fs_corpus")
}

# Numeric identifiers as text, without scientific notation.
id_text <- function(x) {
  if (!is.numeric(x)) {
    x <- trimws(as.character(x))
    x[!nzchar(x)] <- NA_character_
    return(x)
  }
  out <- format(x, scientific = FALSE, trim = TRUE, digits = 15)
  out[is.na(x)] <- NA_character_
  out
}

empty_table <- function(cols) {
  as.data.frame(stats::setNames(replicate(length(cols), character(), simplify = FALSE), cols),
                stringsAsFactors = FALSE)
}

#' @export
print.fs_corpus <- function(x, ...) {
  cat("<FoSci corpus> ", nrow(x$works), " works, ", length(unique(x$authorships$author_id)),
      " authors, ", length(unique(x$works$source_id[!is.na(x$works$source_id)])), " sources, ",
      nrow(x$references), " references\n", sep = "")
  yrs <- if (!all(is.na(x$works$year))) range(x$works$year, na.rm = TRUE)
  if (length(yrs)) cat("  years ", yrs[1], "-", yrs[2], "\n", sep = "")
  if (!is.null(x$provenance$source)) {
    cat("  from ", x$provenance$source, if (!is.null(x$provenance$retrieved_at)) paste0(" (", x$provenance$retrieved_at, ")"),
        "\n", sep = "")
  }
  if (isTRUE(x$provenance$simulated)) cat("  simulated data with known outcomes (attr \"truth\")\n")
  invisible(x)
}

openalex_id <- function(x) if (is.null(x)) NA_character_ else sub("^https://openalex\\.org/", "", x)

# OpenAlex stores abstracts as an inverted index: word -> positions.
abstract_text <- function(inv) {
  if (is.null(inv) || !length(inv)) return(NA_character_)
  pos <- unlist(lapply(names(inv), function(w) stats::setNames(unlist(inv[[w]]), rep(w, length(inv[[w]])))))
  paste(names(sort(pos)), collapse = " ")
}

#' Normalise OpenAlex works into a corpus
#'
#' Turns one or more parsed responses of the OpenAlex `/works` endpoint (from
#' `jsonlite::fromJSON(simplifyVector = FALSE)`) into an `fs_corpus`. The
#' function does not use the network.
#'
#' @param json A parsed response, or a list of them (one per page).
#' @param provenance Passed to [fs_corpus()].
#' @return An `fs_corpus`.
#' @export
#' @examples
#' path <- system.file("extdata", "openalex_example.json", package = "FoSci")
#' fs_normalise_openalex(jsonlite::fromJSON(path, simplifyVector = FALSE))
fs_normalise_openalex <- function(json, provenance = list(source = "openalex")) {
  check_args()
  if (!is.list(json)) stop("`json` must be a list: read it with jsonlite::fromJSON(simplifyVector = FALSE).", call. = FALSE)
  pages <- if (!is.null(json$results)) list(json) else json
  if (!is.list(pages) || !length(pages) || !all(vapply(pages, function(p) is.list(p) && "results" %in% names(p), NA))) {
    stop("`json` is not a response of the OpenAlex /works endpoint: it has no `results`.", call. = FALSE)
  }
  results <- unlist(lapply(pages, function(p) p$results), recursive = FALSE)
  works <- do.call(rbind, c(list(empty_table(c(corpus_columns$works, "issn", "pmid", "pmcid"))), lapply(results, function(w) {
    src <- w$primary_location$source
    data.frame(work_id = openalex_id(w$id), doi = na_chr(sub("^https://doi\\.org/", "", w$doi %||% NA)),
               title = na_chr(w$title), abstract = abstract_text(w$abstract_inverted_index),
               year = na_int(w$publication_year), type = na_chr(w$type),
               source_id = openalex_id(src$id), source_name = na_chr(src$display_name),
               publisher = na_chr(src$host_organization_name), is_retracted = na_lgl(w$is_retracted),
               cited_by_count = na_int(w$cited_by_count), issn = na_chr(src$issn_l),
               pmid = na_chr(sub("^.*/", "", w$ids$pmid %||% NA)),
               pmcid = na_chr(sub("^.*/", "", w$ids$pmcid %||% NA)), stringsAsFactors = FALSE)
  })))
  authorships <- do.call(rbind, c(list(empty_table(c(corpus_columns$authorships, "institution_name"))), lapply(results, function(w) {
    rows <- lapply(w$authorships %||% list(), function(a) {
      inst <- a$institutions %||% list(list())
      do.call(rbind, lapply(inst, function(i) {
        data.frame(work_id = openalex_id(w$id), author_id = openalex_id(a$author$id),
                   author_name = na_chr(a$author$display_name), position = na_chr(a$author_position),
                   institution_id = openalex_id(i$id), ror = na_chr(sub("^https://ror\\.org/", "", i$ror %||% NA)),
                   country_code = na_chr(i$country_code), institution_name = na_chr(i$display_name),
                   stringsAsFactors = FALSE)
      }))
    })
    do.call(rbind, rows)
  })))
  references <- do.call(rbind, c(list(empty_table(corpus_columns$references)), lapply(results, function(w) {
    cited <- unlist(w$referenced_works)
    if (!length(cited)) return(NULL)
    data.frame(work_id = openalex_id(w$id), cited_id = openalex_id(cited), stringsAsFactors = FALSE)
  })))
  # Paging can return a work twice.
  repeated <- unique(works$work_id[duplicated(works$work_id)])
  works <- works[!duplicated(works$work_id), , drop = FALSE]
  if (length(repeated)) {
    authorships <- unique(authorships)
    references <- unique(references)
  }
  fs_corpus(works, authorships, references, provenance)
}

#' Collect works from OpenAlex
#'
#' Queries the OpenAlex `/works` endpoint with a filter (for example a journal,
#' an institution or a topic) and normalises the result. Retracted works, which
#' OpenAlex leaves out by default, are included. Set the environment
#' variable `OPENALEX_API_KEY` for a larger daily budget and for
#' more than 10,000 works. OpenAlex lists at most
#' 100 authors per work in these responses.
#'
#' When more works match than `max_works`, the function warns and retrieves a
#' random sample of them. A sample keeps rates, but loses most citations between
#' works and most members of each group, so prefer complete sets. The provenance records how many works matched (`available`).
#'
#' @param filter An OpenAlex filter string, for example
#'   `"primary_location.source.id:S123,publication_year:2020-2023"`.
#' @param max_works Maximum number of works to retrieve.
#' @param seed Seed of the random sample; the same seed gives the same sample.
#' @return An `fs_corpus` whose provenance records the query and time.
#' @export
#' @examples
#' \donttest{
#' if (curl::has_internet()) {
#'   # try(): the service may not answer.
#'   try(fs_collect_openalex("primary_location.source.id:S207023548,publication_year:2022"))
#' }
#' }
fs_collect_openalex <- function(filter, max_works = 1000, seed = 1) {
  check_args()
  if (!is.character(filter) || length(filter) != 1L || !nzchar(filter)) {
    stop("`filter` must be a single OpenAlex filter string.", call. = FALSE)
  }
  max_works <- suppressWarnings(as.integer(max_works))
  if (length(max_works) != 1L || is.na(max_works) || max_works < 1L) {
    stop("`max_works` must be a positive number.", call. = FALSE)
  }
  select <- "id,ids,doi,title,publication_year,type,is_retracted,primary_location,authorships,referenced_works,cited_by_count,abstract_inverted_index"
  key <- Sys.getenv("OPENALEX_API_KEY")
  pages <- list()
  n <- 0L
  # Without include_pulled OpenAlex leaves out retracted works without notice.
  base <- paste0("https://api.openalex.org/works?include_pulled=true&filter=", utils::URLencode(filter, reserved = TRUE),
                 if (nzchar(key)) paste0("&api_key=", key))
  available <- get_json(paste0(base, "&per-page=1&select=id"))$meta$count %||% 0
  # The first results are not a fair sample of the matching works.
  sampled <- available > max_works
  if (sampled) {
    warning("Retrieving a random sample of ", max_works, " of ", available, " matching works; raise ",
            "`max_works` or narrow the filter to have them all.", call. = FALSE)
  }
  total <- min(available, max_works)
  # Cursors need a key and do not work with samples; pages reach 10,000 works.
  by_cursor <- nzchar(key) && !sampled
  if (total > 10000L && !by_cursor) {
    stop("OpenAlex gives more than 10,000 works only with a key (OPENALEX_API_KEY) and without sampling. ",
         "Narrow the filter.", call. = FALSE)
  }
  pages <- list()
  n <- 0L
  cursor <- "*"
  while (n < total && !is.null(cursor)) {
    json <- get_json(paste0(base, "&per-page=100&select=", select,
                            if (sampled) paste0("&sample=", max_works, "&seed=", seed),
                            if (by_cursor) paste0("&cursor=", utils::URLencode(cursor, reserved = TRUE)) else
                              paste0("&page=", length(pages) + 1L)))
    if (!length(json$results)) break
    if (by_cursor) cursor <- json$meta$next_cursor
    json$results <- utils::head(json$results, total - n)
    pages[[length(pages) + 1L]] <- json
    n <- n + length(json$results)
  }
  fs_normalise_openalex(pages, provenance = list(source = "openalex", query = filter, available = available,
                                                 sampled = sampled, seed = if (sampled) seed,
                                                 retrieved_at = utc_now()))
}

# GET with up to three attempts when the service is busy.
get_text <- function(url) {
  shown <- sub("api_key=[^&]+", "api_key=***", url)
  for (attempt in 1:3) {
    h <- curl::new_handle(useragent = "FoSci R package")
    res <- curl::curl_fetch_memory(url, handle = h)
    if (!res$status_code %in% c(429, 500, 502, 503, 504) || attempt == 3) break
    Sys.sleep(2^attempt)
  }
  out <- rawToChar(res$content)
  Encoding(out) <- "UTF-8"
  if (res$status_code >= 400) {
    said <- tryCatch(jsonlite::fromJSON(out)$message, error = function(e) NULL)
    stop("HTTP ", res$status_code, " from ", shown, if (is.character(said)) paste0("\n", substr(said[1], 1, 300)),
         if (res$status_code == 429 && grepl("openalex", url, fixed = TRUE)) {
           "\nOpenAlex gives a small number of requests per day without a key. Set a free one in OPENALEX_API_KEY."
         }, call. = FALSE)
  }
  out
}

get_json <- function(url) {
  text <- get_text(url)
  out <- tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(out)) stop("Unexpected answer from ", sub("[?].*$", "", url), "; try again later.", call. = FALSE)
  out
}

#' Read and link the Retraction Watch database
#'
#' `fs_read_retraction_watch()` reads the Retraction Watch CSV (distributed
#' openly by Crossref) and keeps the columns used here. `fs_link_retractions()`
#' adds, for each work of a corpus whose DOI appears as an original paper, the
#' nature of the notice, its date, its DOI and the stated reasons.
#'
#' A retraction notice is a document of the publisher; its stated reasons are
#' the publisher's. The linked rows are therefore `documentary` evidence,
#' except notices of nature "Retraction" whose reasons are stated, which are
#' `established` by the publisher and must be cited as such.
#'
#' @param path Path to the CSV file.
#' @return `fs_read_retraction_watch()`: a data frame with columns
#'   `original_doi`, `nature`, `retraction_date`, `retraction_doi`, `reasons`
#'   and `journal`.
#' @export
#' @examples
#' rw <- fs_read_retraction_watch(system.file("extdata", "retraction_watch_example.csv",
#'                                            package = "FoSci"))
#' rw
#' fs_link_retractions(fs_simulate(seed = 1), rw)
fs_read_retraction_watch <- function(path) {
  check_args()
  if (!is_string(path) || !file.exists(path)) stop("File not found: ", paste(path, collapse = " "), call. = FALSE)
  raw <- utils::read.csv(path, stringsAsFactors = FALSE, encoding = "UTF-8", check.names = FALSE)
  key <- tolower(gsub("[^A-Za-z]", "", names(raw)))
  col <- function(k) {
    i <- match(k, key)
    if (is.na(i)) stop("Not a Retraction Watch file: column '", k, "' not found.", call. = FALSE)
    raw[[i]]
  }
  reasons <- gsub("^;|;$", "", gsub("\\s*;\\s*\\+?", ";", sub("^\\+", "", col("reason"))))
  data.frame(original_doi = clean_doi(col("originalpaperdoi")), nature = col("retractionnature"),
             retraction_date = col("retractiondate"), retraction_doi = clean_doi(col("retractiondoi")),
             reasons = reasons, journal = col("journal"), stringsAsFactors = FALSE)
}

#' @rdname fs_read_retraction_watch
#' @param corpus An `fs_corpus`.
#' @param rw A data frame from `fs_read_retraction_watch()`.
#' @return `fs_link_retractions()`: a data frame with one row per matched
#'   notice: `work_id`, `doi`, the notice columns and `evidence_level`.
#' @export
fs_link_retractions <- function(corpus, rw) {
  check_args()
  if (!inherits(corpus, "fs_corpus")) stop("`corpus` must be an fs_corpus.", call. = FALSE)
  need_table(rw, c("original_doi", "nature", "retraction_date", "retraction_doi", "reasons", "journal"), "rw")
  works <- corpus$works[!is.na(corpus$works$doi), c("work_id", "doi")]
  rw$original_doi <- clean_doi(rw$original_doi)
  rw <- rw[!is.na(rw$original_doi), , drop = FALSE]
  out <- merge(works, rw, by.x = "doi", by.y = "original_doi")
  out$evidence_level <- ifelse(out$nature == "Retraction" & !is.na(out$reasons) & nzchar(out$reasons), "established", "documentary")
  out <- out[order(out$work_id, method = "radix"), c("work_id", "doi", "nature", "retraction_date", "retraction_doi",
                                   "reasons", "journal", "evidence_level")]
  rownames(out) <- NULL
  out
}
