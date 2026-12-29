#' Overlapping text
#'
#' Finds groups of works whose abstracts share long runs of words. Texts are
#' compared by the Jaccard similarity of their sequences of `words` consecutive
#' words; two independent texts share almost none.
#'
#' `fs_compare_texts()` does the same for any set of texts, for example peer
#' review reports (template reviews are the mark of a review mill) or the full
#' texts of a few articles, and returns the pairs.
#'
#' @inheritParams fs_signal_retractions
#' @param threshold Minimum Jaccard similarity.
#' @param words Length of the word sequences compared.
#' @param min_words Shorter texts are not compared.
#' @param min_cluster Minimum number of works in a group.
#' @return `fs_signal_text_overlap()`: an `fs_signals` data frame with one row
#'   per work in a group.
#' @family signals
#' @export
#' @examples
#' fs_signal_text_overlap(fs_simulate(seed = 1))
fs_signal_text_overlap <- function(corpus, threshold = 0.2, words = 5, min_words = 20, min_cluster = 2) {
  check_args()
  check_corpus(corpus)
  w <- corpus$works[!is_notice(corpus$works$type), , drop = FALSE]
  g <- similar_groups(similar_pairs(word_runs(w$abstract, words, min_words), threshold), min_cluster)
  signal_frame(
    "text_overlap", "1.0.0", "work", w$work_id[g$item], w$title[g$item],
    observed = g$similarity, statistic = g$similarity, n = g$size, flagged = TRUE,
    detail = sprintf("group X%d (%d works)", g$group, g$size),
    alternatives = c("Versions of one work: preprint, conference paper and article, or a translation.",
                     "Protocols, series and companion papers of one team share descriptions of methods.",
                     "Database records can repeat a publisher's standard text instead of an abstract.")
  )
}

#' @rdname fs_signal_text_overlap
#' @param texts A character vector.
#' @param ids Names of the texts.
#' @return `fs_compare_texts()`: a data frame with one row per pair at or above
#'   the threshold: `a`, `b` and `similarity`, in the order of `ids`.
#' @export
#' @examples
#' reviews <- c(
#'   r1 = "The manuscript is well written but the authors should cite recent work on this topic",
#'   r2 = "Interesting. The manuscript is well written but the authors should cite recent work",
#'   r3 = "The sample is too small to support the second conclusion, and the controls are missing")
#' fs_compare_texts(reviews, min_words = 10)
fs_compare_texts <- function(texts, ids = names(texts), threshold = 0.2, words = 5, min_words = 20) {
  check_args()
  ids <- ids %||% seq_along(texts)
  if (length(ids) != length(texts)) stop("`ids` must have one value per text.", call. = FALSE)
  p <- similar_pairs(word_runs(texts, words, min_words), threshold)
  data.frame(a = ids[p$a], b = ids[p$b], similarity = p$similarity, stringsAsFactors = FALSE)
}

word_runs <- function(texts, words, min_words) {
  lapply(strsplit(as.character(ifelse(is.na(texts), "", plain_text(texts))), " ", fixed = TRUE), function(t) {
    n <- length(t)
    if (n < max(words, min_words)) return(character())
    unique(do.call(paste, lapply(seq_len(words), function(k) t[k:(n - words + k)])))
  })
}

#' Shared reference lists
#'
#' Finds groups of works by different authors whose reference lists are nearly
#' the same. Templates, bought citations and copied introductions leave this
#' trace.
#'
#' @inheritParams fs_signal_text_overlap
#' @param min_references Works with fewer references are not compared.
#' @param different_authors Compare only works without an author in common.
#' @return An `fs_signals` data frame with one row per work in a group.
#' @family signals
#' @export
#' @examples
#' fs_signal_shared_references(fs_simulate(seed = 1))
fs_signal_shared_references <- function(corpus, threshold = 0.5, min_references = 10, min_cluster = 2,
                                        different_authors = TRUE) {
  check_args()
  check_corpus(corpus)
  w <- corpus$works
  refs <- unique(corpus$references[!is.na(corpus$references$cited_id), c("work_id", "cited_id")])
  lists <- unname(split(refs$cited_id, factor(refs$work_id, w$work_id)))
  lists[lengths(lists) < min_references] <- list(character())
  pairs <- similar_pairs(lists, threshold)
  if (different_authors && nrow(pairs)) {
    au <- split(corpus$authorships$author_id, factor(corpus$authorships$work_id, w$work_id))
    apart <- mapply(function(a, b) !any(stats::na.omit(au[[a]]) %in% au[[b]]), pairs$a, pairs$b)
    pairs <- pairs[apart, , drop = FALSE]
  }
  g <- similar_groups(pairs, min_cluster)
  signal_frame(
    "shared_references", "1.0.0", "work", w$work_id[g$item], w$title[g$item],
    observed = g$similarity, statistic = g$similarity, n = g$size, flagged = TRUE,
    detail = sprintf("group R%d (%d works)", g$group, g$size),
    alternatives = c("Versions of one work with authors recorded under different identifiers.",
                     "Narrow topics with a small canonical literature.",
                     "Editorials and introductions of one special issue cite the same articles.")
  )
}

#' Leftovers of generative AI
#'
#' Looks for text that a chatbot writes about itself or that is copied by
#' accident with its answer, such as "as an AI language model" or "regenerate
#' response". It does not judge style: classifiers of "AI-like" prose have high
#' error rates, above all for authors who write in a second language, and this
#' package does not include one. Finding nothing says nothing about AI use.
#'
#' @inheritParams fs_signal_tortured_phrases
#' @param phrases A data frame with columns `phrase` and `meaning`; by default
#'   [fs_ai_phrases()].
#' @return An `fs_signals` data frame with one row per work containing at least
#'   one phrase.
#' @family signals
#' @export
#' @examples
#' fs_signal_ai_text(fs_simulate(seed = 1))
fs_signal_ai_text <- function(corpus, phrases = fs_ai_phrases()) {
  check_args()
  check_corpus(corpus)
  if (!is.data.frame(phrases) || !all(c("phrase", "meaning") %in% names(phrases))) {
    stop("`phrases` needs columns `phrase` and `meaning`.", call. = FALSE)
  }
  phrase_signal(corpus, phrases$phrase, phrases$meaning, "ai_text", "1.0.0",
                c("Articles about chatbots quote their answers.",
                  "The use of AI may be declared in the article and allowed by the journal.",
                  "The phrase may come from the database or the publisher's site, not from the authors."))
}

#' @rdname fs_signal_ai_text
#' @export
fs_ai_phrases <- function() extdata_csv("ai_phrases.csv")

#' Formulaic studies of open datasets
#'
#' Open health datasets make it possible to produce the same article many
#' times by changing the exposure and the outcome. This signal finds works that
#' name an open dataset and whose title has the form "association between A and
#' B", when at least `min_cluster` works of the corpus do so with the same
#' dataset.
#'
#' @inheritParams fs_signal_text_overlap
#' @param datasets Named character vector: the names are the datasets, the
#'   values regular expressions that find them in titles and abstracts.
#' @return An `fs_signals` data frame with one row per work.
#' @family signals
#' @export
#' @examples
#' fs_signal_open_data(fs_simulate(seed = 1))
fs_signal_open_data <- function(corpus, datasets = fs_open_datasets(), min_cluster = 3) {
  check_args()
  check_corpus(corpus)
  if (!is.character(datasets) || is.null(names(datasets))) {
    stop("`datasets` must be a named character vector.", call. = FALSE)
  }
  w <- corpus$works
  title <- ifelse(is.na(w$title), "", w$title)
  frame <- grepl(paste0("\\b(associations?|relationships?|correlations?|links?)\\b.*\\b(between|of|with)\\b|",
                        "\\bassociated with\\b|\\bcausal (effects?|associations?|relationships?)\\b"),
                 title, ignore.case = TRUE, perl = TRUE)
  text <- work_text(w, c("title", "abstract"))
  rows <- lapply(names(datasets), function(d) {
    i <- which(frame & grepl(datasets[[d]], text, ignore.case = TRUE, perl = TRUE))
    if (length(i) >= max(min_cluster, 1)) data.frame(work = i, dataset = d, n = length(i), stringsAsFactors = FALSE)
  })
  rows <- do.call(rbind, rows)
  if (is.null(rows)) return(signal_frame("open_data", "1.0.0", character(), character()))
  by_work <- split(rows, rows$work)
  i <- as.integer(names(by_work))
  n <- vapply(by_work, function(r) max(r$n), 0L, USE.NAMES = FALSE)
  signal_frame(
    "open_data", "1.0.0", "work", w$work_id[i], w$title[i], observed = n, n = n, flagged = TRUE,
    detail = vapply(by_work, function(r) {
      paste0("one of ", r$n, " association studies of ", r$dataset, collapse = "; ")
    }, "", USE.NAMES = FALSE),
    alternatives = c("Open datasets exist to be reused, and most studies of associations are legitimate.",
                     "The dataset may be mentioned for comparison only.",
                     "A corpus collected by topic concentrates studies of the same dataset.")
  )
}

#' @rdname fs_signal_open_data
#' @export
fs_open_datasets <- function() {
  c(NHANES = "\\bNHANES\\b|National Health and Nutrition Examination Survey",
    `UK Biobank` = "\\bUK ?Biobank\\b",
    `Global Burden of Disease` = "\\bGlobal Burden of Disease\\b",
    FAERS = "\\bFAERS\\b|FDA Adverse Event Reporting System",
    CHARLS = "\\bCHARLS\\b|China Health and Retirement Longitudinal Study",
    MIMIC = "\\bMIMIC[- ]?(II|III|IV)\\b",
    TCGA = "\\bTCGA\\b|The Cancer Genome Atlas",
    `Mendelian randomisation on public GWAS` = "\\bMendelian randomi[sz]ation\\b")
}

trust_patterns <- c(
  funding = paste0("\\bfund(ing|ed by)\\b|\\bfinancial support\\b|\\b(study|work|research|paper|project|article) (was|is|has been) ([a-z]+ )?supported by\\b|",
                   "\\bsupported by [^.]{0,80}(grant|fellowship|foundation|ministry|council)|",
                   "\\bgrant (number|no|agreement)\\b|\\bfinanciaci[o\u00f3]n\\b|\\bfinanciad[oa] por\\b"),
  conflicts = paste0("\\b(conflicts?|competing|declarations?) (of )?(financial )?interests?\\b|\\bnothing to disclose\\b|",
                     "\\bconflictos? de inter[e\u00e9]s(es)?\\b"),
  data = paste0("\\bdata (availability|accessibility|sharing)\\b|\\bavailability of data\\b|",
                "\\bdata[^.]{0,80}\\bavailable (from|at|in|on|upon|through|within)\\b|",
                "\\bdisponibilidad de (los )?datos\\b"),
  ethics = paste0("\\bethic(s|al) (approval|committee|statement|review|clearance|board)|\\binstitutional review board\\b|",
                  "\\bapproved by[^.]{0,80}(committee|board)|\\bdeclaration of helsinki\\b|\\binformed consent\\b|",
                  "\\bcomit[e\u00e9] (de |[e\u00e9]tico)|\\bconsentimiento informado\\b"),
  contributions = paste0("\\bauthors?['\u2019]?s?['\u2019]? contributions?\\b|\\bcredit authorship\\b|",
                         "\\bcontribuci[o\u00f3]n(es)? de (los|las) autor[ea]s\\b")
)

#' Trust markers
#'
#' Checks whether the full text of an article declares its funding, conflicts
#' of interest, data availability, ethical approval and author contributions,
#' in English or Spanish. `fs_trust_markers()` works on any text;
#' `fs_signal_trust_markers()` reads `works$full_text` (see
#' [fs_add_full_text()]).
#'
#' The markers are found by their wording. "Found" means that the article says
#' something about it, not that what it says is true or enough. Ethical
#' approval is only expected when the text mentions patients, participants or
#' animals ten times or more; a review of clinical studies can do so as well.
#'
#' @param text A character vector of full texts, not abstracts.
#' @return `fs_trust_markers()`: a data frame of logical columns `funding`,
#'   `conflicts`, `data`, `ethics`, `contributions` and `ethics_expected`, with
#'   one row per text; missing for empty texts.
#' @family signals
#' @export
#' @examples
#' fs_trust_markers("We recruited 40 patients. The authors declare no conflict of interest.")
fs_trust_markers <- function(text) {
  check_args()
  text <- gsub("\\s+", " ", utf8(text))
  blank <- is.na(text) | !nzchar(trimws(text))
  find <- function(p) ifelse(blank, NA, grepl(p, text, ignore.case = TRUE, perl = TRUE))
  out <- as.data.frame(lapply(trust_patterns, find))
  subjects <- paste0("\\b(patients?|participants?|volunteers?|respondents?|mice|rats|",
                     "pacientes?|participantes?|voluntari[oa]s|ratones|ratas)\\b")
  mentions <- vapply(gregexpr(subjects, text, ignore.case = TRUE, perl = TRUE), function(m) sum(m > 0), 0L)
  out$ethics_expected <- ifelse(blank, NA, mentions >= 10)
  out
}

#' @rdname fs_trust_markers
#' @inheritParams fs_signal_retractions
#' @param required Markers that every article is expected to have; ethics is
#'   added where it is expected.
#' @param min_missing Minimum number of missing markers for a work to be
#'   flagged.
#' @return `fs_signal_trust_markers()`: an `fs_signals` data frame with one row
#'   per work with a full text; `observed` is the number of missing markers.
#' @export
fs_signal_trust_markers <- function(corpus, required = c("funding", "conflicts", "data"), min_missing = 2) {
  check_args()
  check_corpus(corpus)
  required <- match.arg(required, names(trust_patterns), several.ok = TRUE)
  need_columns(corpus, "works", "full_text", "fs_add_full_text()")
  w <- corpus$works[!is.na(corpus$works$full_text) & nzchar(trimws(corpus$works$full_text)) &
                      !is_notice(corpus$works$type), , drop = FALSE]
  if (!nrow(w)) return(signal_frame("trust_markers", "1.0.0", character(), character()))
  m <- fs_trust_markers(w$full_text)
  expected <- matrix(names(trust_patterns) %in% required, nrow(m), length(trust_patterns), byrow = TRUE,
                     dimnames = list(NULL, names(trust_patterns)))
  expected[, "ethics"] <- expected[, "ethics"] | m$ethics_expected
  absent <- expected & !as.matrix(m[names(trust_patterns)])
  k <- rowSums(absent)
  signal_frame(
    "trust_markers", "1.0.0", "work", w$work_id, w$title, observed = k, expected = 0, statistic = k,
    n = rowSums(expected), flagged = k >= min_missing,
    detail = ifelse(k > 0, paste("not found:", apply(absent, 1, function(a) paste(names(trust_patterns)[a], collapse = ", "))),
                    "all expected markers found"),
    alternatives = c("The journal may not have asked for these statements when the article was published.",
                     "The statement may be on the publisher's page or in a supplement, not in the text analysed.",
                     "It may be worded in a way, or a language, that the search does not cover.")
  )
}

need_columns <- function(corpus, table, columns, from = NULL) {
  missing <- setdiff(columns, names(corpus[[table]]))
  if (length(missing)) {
    stop("`corpus$", table, "` lacks column(s): ", paste(missing, collapse = ", "),
         if (!is.null(from)) paste0("; see ", from), ".", call. = FALSE)
  }
}
