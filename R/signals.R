#' Retraction rate by journal or publisher
#'
#' Compares the share of retracted works of each unit with the share in the
#' whole corpus. A unit is flagged when the lower bound of its Wilson interval
#' lies above the corpus rate. Works whose retraction status is unknown are
#' left out of both numerator and denominator.
#'
#' @param corpus An `fs_corpus`.
#' @param by Column of `corpus$works` that defines the unit: `"source_id"`
#'   (journal) or `"publisher"`.
#' @param min_works Units with fewer works are reported but never flagged.
#' @param conf Confidence level of the interval.
#' @return An `fs_signals` data frame; see [fs_signals()] for its columns.
#' @family signals
#' @export
#' @examples
#' fs_signal_retractions(fs_simulate(seed = 1))
fs_signal_retractions <- function(corpus, by = c("source_id", "publisher"), min_works = 20, conf = 0.95) {
  check_args()
  check_corpus(corpus)
  by <- match.arg(by)
  w <- corpus$works[!is.na(corpus$works$is_retracted) & !is.na(corpus$works[[by]]) &
                      !is_notice(corpus$works$type), , drop = FALSE]
  p0 <- if (nrow(w)) mean(w$is_retracted) else NA_real_
  units <- sort(unique(w[[by]]), method = "radix")
  n <- vapply(units, function(u) sum(w[[by]] == u), 0)
  k <- vapply(units, function(u) sum(w$is_retracted[w[[by]] == u]), 0)
  ci <- wilson(k, n, conf)
  label <- if (by == "source_id") w$source_name[match(units, w$source_id)] else units
  signal_frame(
    "retractions", "1.0.0", if (by == "source_id") "source" else "publisher", units, label,
    observed = k / n, expected = p0,
    statistic = ifelse(p0 > 0 & p0 < 1, (k - n * p0) / sqrt(n * p0 * (1 - p0)), NA_real_),
    n = n, flagged = n >= min_works & ci$lower > p0,
    detail = sprintf("%d of %d retracted; %d%% interval %.3f-%.3f", k, n, round(conf * 100), ci$lower, ci$upper),
    alternatives = c("Journals that investigate actively retract more, so a high rate can reflect good practice.",
                     "A single mass retraction event can dominate the rate.",
                     "Retraction practices differ across fields and publishers.",
                     "Retraction flags in bibliographic databases are incomplete and delayed.")
  )
}

#' Citation stacking between journals
#'
#' Counts the references from works in journal A to works in journal B within
#' the corpus, and compares each flow with the flow expected if A cited
#' journals in proportion to how much the whole corpus cites them. A pair is
#' flagged when the observed flow is at least `ratio` times the expected flow
#' and at least `min_flow` references. Flagged pairs whose reverse is also
#' flagged are marked `reciprocal`. Journal self-citation shares far above the
#' corpus median (robust z of at least `z`) are reported as `source` rows.
#'
#' Only references to works inside the corpus are counted, so the baseline is
#' the corpus, not the field.
#'
#' @inheritParams fs_signal_retractions
#' @param ratio Minimum observed-to-expected ratio for a pair to be flagged.
#' @param min_flow Minimum number of references for a pair or a journal to be
#'   flagged.
#' @param z Minimum robust z of the self-citation share.
#' @param min_sources With fewer citing journals, self-citation shares are
#'   reported but not judged.
#' @return An `fs_signals` data frame.
#' @family signals
#' @export
#' @examples
#' s <- fs_signal_citation_stacking(fs_simulate(seed = 1))
#' s[s$flagged, ]
fs_signal_citation_stacking <- function(corpus, ratio = 3, min_flow = 10, z = 3, min_sources = 8) {
  check_args()
  check_corpus(corpus)
  src <- stats::setNames(corpus$works$source_id, corpus$works$work_id)
  refs <- corpus$references
  refs$from <- unname(src[refs$work_id])
  refs$to <- unname(src[refs$cited_id])
  refs <- refs[!is.na(refs$from) & !is.na(refs$to), , drop = FALSE]
  alts <- c("Journals in the same narrow specialty legitimately cite each other heavily.",
            "The corpus may cover only part of the citing field, inflating within-corpus flows.",
            "Special issues, editorial series and review journals concentrate citations.")
  if (!nrow(refs)) return(signal_frame("citation_stacking", "1.1.0", character(), character()))
  refs <- unique(refs[, c("work_id", "cited_id", "from", "to")])
  units <- sort(unique(c(refs$from, refs$to)), method = "radix")
  name <- corpus$works$source_name[match(units, corpus$works$source_id)]
  name <- stats::setNames(ifelse(is.na(name), units, name), units)
  count <- function(x) stats::setNames(tabulate(match(x, units), length(units)), units)
  out_n <- count(refs$from)
  self <- data.frame(from = units[out_n > 0], stringsAsFactors = FALSE)
  self$Freq <- as.numeric(count(refs$from[refs$from == refs$to])[self$from])
  # Baseline: how much journals other than A cite B, excluding self-citations,
  # so that the flow being tested does not inflate its own expectation.
  cross <- refs[refs$from != refs$to, , drop = FALSE]
  # One row per citing and cited journal.
  code <- (match(cross$from, units) - 1) * length(units) + match(cross$to, units)
  pair <- sort(unique(code))
  flows <- data.frame(from = units[(pair - 1) %/% length(units) + 1], to = units[(pair - 1) %% length(units) + 1],
                      Freq = as.numeric(tabulate(match(code, pair), length(pair))), stringsAsFactors = FALSE)
  in_n <- count(cross$to)
  cross_out <- count(cross$from)
  others_to_b <- as.numeric(in_n[flows$to]) - flows$Freq
  others_total <- nrow(cross) - as.numeric(cross_out[flows$from]) -
    as.numeric(cross_out[flows$to])
  flows$expected <- as.numeric(cross_out[flows$from]) * pmax(others_to_b, 0.5) / pmax(others_total, 1)
  flows$ratio <- flows$Freq / flows$expected
  flows$flagged <- flows$ratio >= ratio & flows$Freq >= min_flow
  key <- paste(flows$from, flows$to, sep = "->", recycle0 = TRUE)
  reverse <- paste(flows$to, flows$from, sep = "->")
  recip <- flows$flagged & reverse %in% key[flows$flagged]
  pairs <- signal_frame(
    "citation_stacking", "1.1.0", "source_pair", key,
    unname(paste(name[flows$from], name[flows$to], sep = " -> ", recycle0 = TRUE)),
    observed = flows$Freq, expected = flows$expected, statistic = flows$ratio,
    n = as.numeric(out_n[flows$from]), flagged = flows$flagged,
    detail = ifelse(recip, "reciprocal", ifelse(flows$flagged, "one-way", NA_character_)),
    alternatives = alts
  )
  self$out <- as.numeric(out_n[self$from])
  self$share <- self$Freq / self$out
  # A robust z needs enough journals to compare with.
  zs <- if (nrow(self) >= min_sources) robust_z(self$share) else rep(NA_real_, nrow(self))
  selfs <- signal_frame(
    "citation_stacking", "1.1.0", "source", self$from, unname(name[self$from]),
    observed = self$share, expected = stats::median(self$share), statistic = zs, n = self$out,
    flagged = ifelse(is.na(zs), NA, zs >= z & self$Freq >= min_flow), detail = "journal self-citation share",
    alternatives = alts
  )
  bind_signals(pairs, selfs)
}

#' Template titles
#'
#' Finds groups of works whose titles are near-duplicates: the same sentence
#' frame with a few words swapped, a known feature of paper mill output.
#' Titles are compared by the Jaccard similarity of their character 4-grams,
#' in any script, ignoring mark-up and prefixes such as "RETRACTED:";
#' pairs at or above `threshold` are linked and groups of at least
#' `min_cluster` works are reported, one row per work.
#'
#' @inheritParams fs_signal_retractions
#' @param threshold Minimum Jaccard similarity of two titles.
#' @param min_cluster Minimum number of works in a group.
#' @param min_chars Shorter titles are not compared: "Editorial" or "Book
#'   review" repeat for obvious reasons.
#' @return An `fs_signals` data frame with one row per work in a group; the
#'   group is named in `detail`.
#' @family signals
#' @export
#' @examples
#' fs_signal_title_templates(fs_simulate(seed = 1))
fs_signal_title_templates <- function(corpus, threshold = 0.5, min_cluster = 3, min_chars = 25) {
  check_args()
  check_corpus(corpus)
  alts <- c("Conference series and journals with standard title formats.",
            "Serial works by the same team (parts I, II, III) or translations.",
            "Duplicate records of the same work in the database.")
  norm <- sub("^(retracted|withdrawn)( article| paper| chapter)? ", "", plain_text(corpus$works$title))
  keep <- !is.na(corpus$works$title) & !is_notice(corpus$works$type) & nchar(norm) >= max(4, min_chars)
  w <- corpus$works[keep, , drop = FALSE]
  norm <- norm[keep]
  grams <- lapply(norm, function(t) unique(substring(t, 1:(nchar(t) - 3), 4:nchar(t))))
  g <- similar_groups(similar_pairs(grams, threshold), min_cluster)
  signal_frame(
    "title_templates", "1.1.0", "work", w$work_id[g$item], w$title[g$item],
    observed = g$similarity, statistic = g$similarity, n = g$size, flagged = TRUE,
    detail = sprintf("group T%d (%d works)", g$group, g$size), alternatives = alts
  )
}

#' Tortured phrases
#'
#' Looks for "tortured phrases" in titles and abstracts: established terms
#' replaced by awkward synonyms (for example "counterfeit consciousness" for
#' "artificial intelligence"), typically produced by paraphrasing software to
#' disguise plagiarism. Works without title and abstract cannot be screened;
#' their number is stored in the attribute `"not_screened"`.
#'
#' @inheritParams fs_signal_retractions
#' @param phrases A data frame with columns `tortured` and `expected`; by
#'   default [fs_tortured_phrases()].
#' @return An `fs_signals` data frame with one row per work containing at
#'   least one phrase.
#' @family signals
#' @export
#' @examples
#' fs_signal_tortured_phrases(fs_simulate(seed = 1))
fs_signal_tortured_phrases <- function(corpus, phrases = fs_tortured_phrases()) {
  check_args()
  check_corpus(corpus)
  if (!is.data.frame(phrases) || !all(c("tortured", "expected") %in% names(phrases))) {
    stop("`phrases` needs columns `tortured` and `expected`.", call. = FALSE)
  }
  phrase_signal(corpus, phrases$tortured, phrases$expected, "tortured_phrases", "1.1.0",
                c("Machine translation or writing in a second language.",
                  "Legitimate use of the phrase in its own sense.",
                  "OCR or metadata errors in the title or abstract."))
}

# One row per work whose text contains any of the phrases.
phrase_signal <- function(corpus, phrases, meaning, signal, version, alternatives) {
  w <- corpus$works
  text <- work_text(w)
  hits <- phrase_hits(text, phrases)
  by_work <- split(hits$phrase, hits$text)
  found <- as.integer(names(by_work))
  out <- signal_frame(
    signal, version, "work", w$work_id[found], w$title[found],
    observed = lengths(by_work, use.names = FALSE), n = lengths(by_work, use.names = FALSE), flagged = TRUE,
    detail = vapply(by_work, function(h) {
      paste0("\"", phrases[h], "\" (for \"", meaning[h], "\")", collapse = "; ")
    }, "", USE.NAMES = FALSE),
    alternatives = alternatives
  )
  attr(out, "not_screened") <- sum(!nzchar(text))
  out
}

#' Tortured phrase dictionary
#'
#' A small starting list of tortured phrases. `source` says where each comes
#' from: Table 1 of the article that introduced the concept, or a compilation of
#' further synonym swaps that are not in that table. Phrases of the table that
#' are also ordinary English ("huge information") are left out. The list is
#' illustrative, not exhaustive: pass your own, for example from the
#' Problematic Paper Screener, to [fs_signal_tortured_phrases()].
#'
#' @return A data frame with columns `tortured`, `expected` and `source`.
#' @references Cabanac, G., Labbé, C. and Magazinov, A. (2021). Tortured
#'   phrases: A dubious writing style emerging in science. Evidence of
#'   critical issues affecting established journals. arXiv:2107.06751.
#' @export
#' @examples
#' fs_tortured_phrases()
fs_tortured_phrases <- function() extdata_csv("tortured_phrases.csv")

#' Unusual productivity of individual authors
#'
#' Counts works per author and year and flags author-years far above the
#' corpus distribution (robust z of at least `z` and at least `min_works`
#' works). When more than half of the author-years have the same count, the
#' median absolute deviation is zero and the standard deviation is used
#' instead, which makes the signal less sensitive. This signal concerns individuals, so it only runs with
#' `include_individuals = TRUE`, and its results must not be published as a
#' list of names: high productivity has many legitimate causes.
#'
#' @inheritParams fs_signal_retractions
#' @param include_individuals Must be `TRUE`; a deliberate choice to compute
#'   person-level signals.
#' @param min_works Minimum works in a year for an author-year to be flagged.
#' @param z Minimum robust z.
#' @return An `fs_signals` data frame with one row per author-year.
#' @family signals
#' @export
#' @examples
#' s <- fs_signal_productivity(fs_simulate(seed = 1), include_individuals = TRUE)
#' s[s$flagged, ]
fs_signal_productivity <- function(corpus, include_individuals = FALSE, min_works = 10, z = 4) {
  check_args()
  check_corpus(corpus)
  check_individuals(include_individuals)
  au <- unique(corpus$authorships[!is.na(corpus$authorships$author_id), c("work_id", "author_id")])
  au$year <- corpus$works$year[match(au$work_id, corpus$works$work_id)]
  au <- au[!is_notice(corpus$works$type[match(au$work_id, corpus$works$work_id)]), , drop = FALSE]
  au <- au[!is.na(au$year), , drop = FALSE]
  if (!nrow(au)) return(signal_frame("productivity", "1.0.0", character(), character()))
  counts <- stats::aggregate(work_id ~ author_id + year, data = au, FUN = length)
  zs <- robust_z(counts$work_id)
  signal_frame(
    "productivity", "1.0.0", "author_year", paste(counts$author_id, counts$year, sep = "@", recycle0 = TRUE),
    NA_character_, observed = counts$work_id, expected = stats::median(counts$work_id),
    statistic = zs, n = counts$work_id, flagged = zs >= z & counts$work_id >= min_works,
    detail = NA_character_,
    alternatives = c("Large consortia and multi-centre studies list many authors on many works.",
                     "Author disambiguation can merge different people with similar names.",
                     "Field norms differ by orders of magnitude (e.g. high-energy physics).",
                     "Editorials, letters and conference abstracts may be counted as works.")
  )
}

#' Compute all signals for a corpus
#'
#' Runs every signal that needs only the corpus and does not concern individual
#' people. Signals that need optional columns ([fs_corpus()]) are skipped when
#' the corpus lacks them; `attr(x, "skipped")` names them.
#'
#' Every signal function returns the same columns:
#'
#' * `signal`, `method_version`: what was computed, with which version of the
#'   method;
#' * `unit_type`, `unit_id`, `unit_label`: what it was computed for;
#' * `observed`, `expected`, `statistic`, `n`: the numbers behind it;
#' * `flagged`: whether it passes the threshold. Unflagged rows are kept so
#'   that thresholds can be examined;
#' * `evidence_level`: always `"signal"`;
#' * `detail`, `alternatives`: what was found and how else it can be
#'   explained.
#'
#' Records of type retraction, erratum, paratext and the like are notices about
#' works, not works, and are left out of the signals they would distort.
#'
#' Rows are ordered by unit identifier, never by score. The more signals are
#' computed, the more units are flagged by chance.
#'
#' @inheritParams fs_signal_retractions
#' @param signals Names of the signals to compute; by default all. To change
#'   thresholds, call the signal functions themselves.
#' @return An `fs_signals` data frame.
#' @family signals
#' @seealso [fs_threats()] for what each signal is meant to find.
#' @export
#' @examples
#' s <- fs_signals(fs_simulate(seed = 1))
#' s
#' attr(s, "skipped")
fs_signals <- function(corpus, signals = NULL) {
  check_args()
  check_corpus(corpus)
  available <- list(
    retractions = fs_signal_retractions, citation_stacking = fs_signal_citation_stacking,
    title_templates = fs_signal_title_templates, tortured_phrases = fs_signal_tortured_phrases,
    text_overlap = fs_signal_text_overlap, shared_references = fs_signal_shared_references,
    ai_text = fs_signal_ai_text, open_data = fs_signal_open_data,
    source_growth = fs_signal_source_growth, affiliations = fs_signal_affiliations,
    journal_identity = fs_signal_journal_identity, review_times = fs_signal_review_times,
    trust_markers = fs_signal_trust_markers, contacts = fs_signal_contacts,
    citation_rings = fs_signal_citation_rings, endogeny = fs_signal_endogeny,
    institutions = fs_signal_institutions, excess_words = fs_signal_excess_words
  )
  signals <- signals %||% names(available)
  unknown <- setdiff(signals, names(available))
  if (length(unknown)) {
    stop("Unknown signal(s): ", paste(unknown, collapse = ", "), ". Available: ",
         paste(names(available), collapse = ", "), ".", call. = FALSE)
  }
  has <- function(table, columns) all(columns %in% names(corpus[[table]]))
  ready <- c(review_times = has("works", c("received", "accepted")), trust_markers = has("works", "full_text"),
             contacts = has("authorships", "email"))
  skipped <- intersect(signals, names(ready)[!ready])
  out <- do.call(bind_signals, lapply(available[setdiff(signals, skipped)], function(f) f(corpus)))
  attr(out, "skipped") <- skipped
  out
}

bind_signals <- function(...) {
  all_parts <- unname(list(...))
  parts <- Filter(function(x) nrow(x) > 0, all_parts)
  out <- if (length(parts)) do.call(rbind, lapply(parts, as.data.frame)) else
    as.data.frame(signal_frame("none", "1.0.0", character(), character()))
  rownames(out) <- NULL
  structure(out, class = c("fs_signals", "data.frame"),
            computed = unique(unlist(lapply(all_parts, attr, "computed"))))
}

check_corpus <- function(corpus) {
  if (!inherits(corpus, "fs_corpus")) stop("`corpus` must be an fs_corpus; see fs_corpus().", call. = FALSE)
}

#' @export
print.fs_signals <- function(x, ...) {
  if (!all(c("signal", "flagged") %in% names(x))) return(print(as.data.frame(x), ...))
  cat("<FoSci signals> ", nrow(x), " rows, ", sum(x$flagged, na.rm = TRUE), " flagged\n", sep = "")
  if (nrow(x)) {
    tab <- table(x$signal, factor(x$flagged, c(TRUE, FALSE), c("flagged", "not flagged")))
    print(tab)
  }
  if (length(attr(x, "skipped"))) {
    cat("Not computed, the corpus lacks the data: ", paste(attr(x, "skipped"), collapse = ", "), "\n", sep = "")
  }
  cat("Signals are not evidence of misconduct; see the `alternatives` column.\n")
  invisible(x)
}
