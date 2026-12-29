#' Identity of journals
#'
#' A hijacked journal is a site that takes the name and ISSN of a real one.
#' This signal looks for what that leaves in bibliographic data: an ISSN that
#' cannot exist (its check digit is wrong), one ISSN with several journal
#' names, and one name with several ISSNs. With a list of known hijacked
#' journals it also reports the journals of the corpus on it.
#'
#' The package has no such list, because it would soon be out of date.
#' Retraction Watch keeps one, the Hijacked Journal Checker.
#'
#' @inheritParams fs_signal_retractions
#' @param hijacked Optional data frame with a column `name`, a column `issn`,
#'   or both.
#' @return An `fs_signals` data frame with one row per journal
#'   (`source_id`).
#' @family signals
#' @export
#' @examples
#' s <- fs_signal_journal_identity(fs_simulate(seed = 1))
#' s[s$flagged, c("unit_id", "detail")]
fs_signal_journal_identity <- function(corpus, hijacked = NULL) {
  check_args()
  check_corpus(corpus)
  w <- corpus$works
  if (is.null(w$issn)) w$issn <- rep(NA_character_, nrow(w))
  w$issn <- clean_issn(w$issn)
  w <- w[!is.na(w$source_id), , drop = FALSE]
  s <- unique(w[, c("source_id", "source_name", "issn")])
  s$name <- plain_text(s$source_name)
  s$name[!nzchar(s$name)] <- NA_character_
  units <- unique(s$source_id)
  # How many different values of `what` go with each value of `key`.
  several <- function(key, what) {
    d <- unique(data.frame(key = s[[key]], what = s[[what]], stringsAsFactors = FALSE))
    d <- d[!is.na(d$key) & !is.na(d$what), , drop = FALSE]
    s[[key]] %in% d$key[duplicated(d$key)]
  }
  listed <- rep(FALSE, nrow(s))
  if (!is.null(hijacked)) {
    if (!is.data.frame(hijacked) || !any(c("name", "issn") %in% names(hijacked))) {
      stop("`hijacked` needs a column `name` or `issn`.", call. = FALSE)
    }
    known <- function(x) x[!is.na(x) & nzchar(x)]
    if ("name" %in% names(hijacked)) listed <- listed | s$name %in% known(plain_text(hijacked$name))
    if ("issn" %in% names(hijacked)) listed <- listed | s$issn %in% known(clean_issn(hijacked$issn))
  }
  problems <- cbind(
    `ISSN with a wrong check digit` = !is.na(s$issn) & !valid_issn(s$issn),
    `ISSN also used under another name` = several("issn", "name"),
    `name also used with another ISSN` = several("name", "issn"),
    `on the list of hijacked journals supplied` = listed
  )
  found <- lapply(units, function(u) colnames(problems)[colSums(problems[s$source_id == u, , drop = FALSE]) > 0])
  signal_frame(
    "journal_identity", "1.0.0", "source", units, s$source_name[match(units, s$source_id)],
    observed = lengths(found), n = vapply(units, function(u) sum(w$source_id == u), 0L, USE.NAMES = FALSE),
    flagged = lengths(found) > 0,
    detail = ifelse(lengths(found) > 0, vapply(found, paste, "", collapse = "; "), NA_character_),
    alternatives = c("Print and electronic editions have different ISSNs.",
                     "Journals change their name, and unrelated journals can share one.",
                     "Typing errors in the database.",
                     "The genuine journal carries the same name and ISSN as its clone: check which site published the work.")
  )
}

clean_issn <- function(x) {
  x <- toupper(gsub("[^0-9Xx]", "", as.character(x)))
  x[!nzchar(x)] <- NA_character_
  x
}

valid_issn <- function(x) {
  vapply(x, function(i) {
    if (is.na(i) || !grepl("^[0-9]{7}[0-9X]$", i)) return(FALSE)
    d <- strsplit(i, "")[[1]]
    sum(as.integer(d[1:7]) * 8:2, if (d[8] == "X") 10L else as.integer(d[8])) %% 11 == 0
  }, NA, USE.NAMES = FALSE)
}

#' Review times
#'
#' Compares the dates on which works were received and accepted. A work is
#' flagged when it was accepted within `min_days`, or before it was received. A
#' journal is flagged when the lower bound of the Wilson interval of its share
#' of works accepted within `fast_days` lies above the share of the corpus.
#'
#' @inheritParams fs_signal_retractions
#' @param min_days,fast_days Days from reception to acceptance; see above.
#' @return An `fs_signals` data frame with one row per dated work and one per
#'   journal.
#' @family signals
#' @seealso [fs_add_review_dates()] gets the dates from PubMed.
#' @export
#' @examples
#' s <- fs_signal_review_times(fs_simulate(seed = 1))
#' s[s$flagged & s$unit_type == "source", c("unit_id", "detail")]
fs_signal_review_times <- function(corpus, min_days = 7, fast_days = 21, min_works = 20, conf = 0.95) {
  check_args()
  check_corpus(corpus)
  need_columns(corpus, "works", c("received", "accepted"), "fs_add_review_dates()")
  w <- corpus$works
  w <- w[!is_notice(w$type), , drop = FALSE]
  days <- as.numeric(as_date(w$accepted) - as_date(w$received))
  w <- w[!is.na(days), , drop = FALSE]
  days <- days[!is.na(days)]
  alts <- c("The date received can be that of a resubmission or of the last version.",
            "Editorials, invited papers and works reviewed before for another journal need less time.",
            "Registered reports and urgent topics have fast tracks.",
            "Errors in the dates that the publisher supplied.")
  works <- signal_frame(
    "review_times", "1.0.0", "work", w$work_id, w$title, observed = days,
    expected = stats::median(days), statistic = days, n = 1L, flagged = days <= min_days,
    detail = ifelse(days < 0, "accepted before it was received", sprintf("accepted after %.0f days", days)),
    alternatives = alts
  )
  fast <- (days <= fast_days)[!is.na(w$source_id)]
  src <- w$source_id[!is.na(w$source_id)]
  units <- sort(unique(src), method = "radix")
  n <- vapply(units, function(u) sum(src == u), 0L, USE.NAMES = FALSE)
  k <- vapply(units, function(u) sum(fast[src == u]), 0L, USE.NAMES = FALSE)
  p0 <- if (length(fast)) mean(fast) else NA_real_
  sources <- signal_frame(
    "review_times", "1.0.0", "source", units, w$source_name[match(units, w$source_id)],
    observed = k / n, expected = p0, statistic = k / n, n = n,
    flagged = n >= min_works & wilson(k, n, conf)$lower > p0,
    detail = sprintf("%d of %d accepted within %.0f days", k, n, fast_days), alternatives = alts
  )
  bind_signals(works, sources)
}

as_date <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x))
  as.Date(substr(as.character(x), 1, 10), format = "%Y-%m-%d")
}

#' Sudden growth of journals
#'
#' Compares the works of each journal in each year with those of the year
#' before. A journal and year are flagged when the growth is at least `ratio`
#' times that of the rest of the corpus, with at least `min_works` works. Mass
#' special issues and journals taken over by paper mills grow in this way.
#'
#' The corpus must contain all the works of its journals in the years compared:
#' a sample, or a year in progress, says nothing about growth. Corpora that
#' [fs_collect_openalex()] sampled are reported but not judged.
#'
#' @inheritParams fs_signal_retractions
#' @param ratio Minimum growth relative to the rest of the corpus.
#' @return An `fs_signals` data frame with one row per journal and year with
#'   works in the year before.
#' @family signals
#' @export
#' @examples
#' s <- fs_signal_source_growth(fs_simulate(seed = 1))
#' s[s$flagged, c("unit_id", "observed", "expected", "detail")]
fs_signal_source_growth <- function(corpus, ratio = 3, min_works = 30) {
  check_args()
  check_corpus(corpus)
  w <- corpus$works[!is.na(corpus$works$source_id) & !is.na(corpus$works$year) &
                      !is_notice(corpus$works$type), , drop = FALSE]
  empty <- signal_frame("source_growth", "1.0.0", character(), character())
  if (!nrow(w)) return(empty)
  d <- stats::aggregate(list(n = w$work_id), list(source = w$source_id, year = w$year), length)
  before <- d$n[match(paste(d$source, d$year - 1), paste(d$source, d$year))]
  total <- tapply(d$n, d$year, sum)
  rest <- as.numeric(total[as.character(d$year)]) - d$n
  rest_before <- as.numeric(total[as.character(d$year - 1)]) - before
  # Without other journals to compare with, the reference is no growth.
  expected <- ifelse(rest > 0 & rest_before > 0, rest / rest_before, 1)
  keep <- !is.na(before)
  d <- d[keep, , drop = FALSE]
  before <- before[keep]
  expected <- expected[keep]
  growth <- d$n / before
  signal_frame(
    "source_growth", "1.0.0", "source_year", paste(d$source, d$year, sep = "@", recycle0 = TRUE),
    w$source_name[match(d$source, w$source_id)], observed = growth, expected = expected,
    statistic = growth / expected, n = d$n,
    flagged = if (isTRUE(corpus$provenance$sampled)) NA else growth / expected >= ratio & d$n >= min_works,
    detail = sprintf("%d works in %d, %d the year before", d$n, d$year, before),
    alternatives = c("The database may have begun to index the journal in that year.",
                     "The journal may be new, have merged with another or have cleared a backlog.",
                     "Conference proceedings and supplements appear all at once.",
                     "The corpus may not contain all the works of the earlier year.")
  )
}

#' Many affiliations
#'
#' Flags works in which some author declares at least `min_institutions`
#' institutions. Affiliations can be bought to raise the position of an
#' institution in rankings. The result names the work, not the author.
#'
#' @inheritParams fs_signal_retractions
#' @param min_institutions Minimum number of institutions of one author.
#' @return An `fs_signals` data frame with one row per flagged work.
#' @family signals
#' @export
#' @examples
#' fs_signal_affiliations(fs_simulate(seed = 1))
fs_signal_affiliations <- function(corpus, min_institutions = 5) {
  check_args()
  check_corpus(corpus)
  a <- corpus$authorships
  a <- unique(a[!is.na(a$author_id) & !is.na(a$institution_id), c("work_id", "author_id", "institution_id"), drop = FALSE])
  if (!nrow(a)) return(signal_frame("affiliations", "1.0.0", character(), character()))
  n <- stats::aggregate(list(n = a$institution_id), list(work = a$work_id, author = a$author_id), length)
  n <- n[n$n >= min_institutions, , drop = FALSE]
  works <- unique(n$work)
  top <- vapply(works, function(x) max(n$n[n$work == x]), 0L, USE.NAMES = FALSE)
  signal_frame(
    "affiliations", "1.0.0", "work", works, corpus$works$title[match(works, corpus$works$work_id)],
    observed = top, statistic = top, n = top, flagged = TRUE,
    detail = sprintf("an author with %d institutions", top),
    alternatives = c("Databases list a university, its hospital and its institute as separate institutions.",
                     "Clinical and joint appointments are common in some countries and fields.",
                     "Researchers who move keep the affiliation where the work was done.")
  )
}

#' Shared contact addresses
#'
#' Finds e-mail addresses given for different authors in different works. When
#' a third party submits manuscripts for others, it often leaves its own
#' address. Needs a column `email` in `corpus$authorships`. Addresses are
#' masked in the result.
#'
#' @inheritParams fs_signal_retractions
#' @param min_authors Minimum number of authors with the same address.
#' @return An `fs_signals` data frame with one row per work with a shared
#'   address.
#' @family signals
#' @export
#' @examples
#' fs_signal_contacts(fs_simulate(seed = 1))
fs_signal_contacts <- function(corpus, min_authors = 2) {
  check_args()
  check_corpus(corpus)
  need_columns(corpus, "authorships", "email")
  a <- corpus$authorships
  a$email <- tolower(trimws(a$email))
  a <- unique(a[grepl("@", a$email, fixed = TRUE) & !is.na(a$author_id), c("work_id", "author_id", "email"), drop = FALSE])
  distinct <- function(x) length(unique(x))
  authors <- tapply(a$author_id, a$email, distinct)
  works <- tapply(a$work_id, a$email, distinct)
  shared <- names(authors)[authors >= min_authors & works >= 2]
  a <- unique(a[a$email %in% shared, c("work_id", "email"), drop = FALSE])
  by_work <- split(a$email, a$work_id)
  n <- vapply(by_work, function(e) max(authors[e]), 0, USE.NAMES = FALSE)
  signal_frame(
    "contacts", "1.0.0", "work", names(by_work),
    corpus$works$title[match(names(by_work), corpus$works$work_id)],
    observed = n, statistic = n, n = n, flagged = TRUE,
    detail = vapply(by_work, function(e) {
      paste0(sub("^(.).*(@.*)$", "\\1***\\2", e), " given for ", authors[e], " authors in ", works[e], " works",
             collapse = "; ")
    }, "", USE.NAMES = FALSE),
    alternatives = c("Groups and departments use a common address.",
                     "One author can have several identifiers in the database.",
                     "The submitting author's address may be recorded for all authors.")
  )
}

#' References to retracted works
#'
#' Finds the works that cite a retracted work, to see how far it has spread.
#' Only those published after the year of the retraction are flagged: the others
#' could not know.
#'
#' @inheritParams fs_signal_retractions
#' @param retractions Result of [fs_link_retractions()]. The retracted works
#'   have to be in the corpus.
#' @return An `fs_signals` data frame with one row per citing work.
#' @family signals
#' @export
#' @examples
#' x <- fs_simulate(seed = 1)
#' rw <- fs_read_retraction_watch(system.file("extdata", "retraction_watch_example.csv",
#'                                            package = "FoSci"))
#' fs_signal_retracted_references(x, fs_link_retractions(x, rw))
fs_signal_retracted_references <- function(corpus, retractions) {
  check_args()
  check_corpus(corpus)
  if (!is.data.frame(retractions) || !all(c("work_id", "nature", "retraction_date") %in% names(retractions))) {
    stop("`retractions` must come from fs_link_retractions().", call. = FALSE)
  }
  r <- retractions[retractions$nature == "Retraction", , drop = FALSE]
  r$year <- as.integer(format(notice_date(r$retraction_date), "%Y"))
  refs <- unique(corpus$references[corpus$references$cited_id %in% r$work_id, c("work_id", "cited_id"), drop = FALSE])
  i <- match(refs$work_id, corpus$works$work_id)
  refs <- refs[!is.na(i), , drop = FALSE]
  year <- corpus$works$year[i[!is.na(i)]]
  refs$after <- (year > r$year[match(refs$cited_id, r$work_id)]) %in% TRUE
  by_work <- split(refs, refs$work_id)
  n <- vapply(by_work, nrow, 0L, USE.NAMES = FALSE)
  after <- vapply(by_work, function(d) sum(d$after), 0L, USE.NAMES = FALSE)
  signal_frame(
    "retracted_references", "1.0.0", "work", names(by_work),
    corpus$works$title[match(names(by_work), corpus$works$work_id)],
    observed = after, statistic = after, n = n, flagged = after > 0,
    detail = sprintf("cites %d retracted work(s), %d after the year of the retraction", n, after),
    alternatives = c("The work may cite the article to discuss its retraction.",
                     "It may have been accepted before the retraction was published.",
                     "Publishers do not always mark retracted articles clearly.")
  )
}

# Retraction Watch writes month/day/year; ISO dates are accepted as well.
notice_date <- function(x) {
  x <- sub(" .*$", "", as.character(x))
  out <- as.Date(x, format = "%m/%d/%Y")
  iso <- grepl("^\\d{4}-", x)
  out[iso] <- as.Date(x[iso], format = "%Y-%m-%d")
  out
}

#' Sneaked references
#'
#' Compares the references registered in the metadata of a work with those
#' printed in the article. References that exist only in the metadata add
#' citations that no reader can see.
#'
#' @inheritParams fs_signal_retractions
#' @param printed Data frame with columns `work_id` and `cited_id`: the
#'   references as they appear in the article (PDF or HTML), with the same
#'   identifiers as `corpus$references`. Only works in it are compared.
#' @param min_extra Minimum number of extra references for a work to be
#'   flagged.
#' @return An `fs_signals` data frame with one row per work compared.
#' @family signals
#' @export
#' @examples
#' x <- fs_simulate(seed = 1)
#' printed <- x$references[x$references$work_id == "W0001", ]
#' fs_signal_sneaked_references(x, printed[-(1:4), ])
fs_signal_sneaked_references <- function(corpus, printed, min_extra = 3) {
  check_args()
  check_corpus(corpus)
  if (!is.data.frame(printed) || !all(c("work_id", "cited_id") %in% names(printed))) {
    stop("`printed` needs columns `work_id` and `cited_id`.", call. = FALSE)
  }
  works <- intersect(corpus$works$work_id, id_text(printed$work_id))
  refs <- function(d, u) unique(stats::na.omit(id_text(d$cited_id)[id_text(d$work_id) == u]))
  registered <- lapply(works, refs, d = corpus$references)
  in_print <- lapply(works, refs, d = printed)
  extra <- lengths(Map(setdiff, registered, in_print))
  signal_frame(
    "sneaked_references", "1.0.0", "work", works, corpus$works$title[match(works, corpus$works$work_id)],
    observed = lengths(registered), expected = lengths(in_print), statistic = extra,
    n = lengths(registered), flagged = extra >= min_extra,
    detail = sprintf("%d of %d registered references not found in print", extra, lengths(registered)),
    alternatives = c("Printed references without an identifier, or with a wrong one, look absent.",
                     "References in notes and supplements may be missing from the list extracted.",
                     "The metadata may belong to another version of the article.")
  )
}

#' Silent changes
#'
#' Compares two versions of a corpus collected at different times and finds
#' the works whose title, abstract, authors or references changed. Changes
#' announced in a correction notice are normal; the others are worth a look.
#'
#' @param old,new Two `fs_corpus` objects with the same identifiers.
#' @param corrected Identifiers of the works that have a published correction;
#'   they are reported but not flagged.
#' @return An `fs_signals` data frame with one row per work that changed.
#' @family signals
#' @export
#' @examples
#' old <- fs_simulate(seed = 1)
#' new <- old
#' new$works$title[1] <- "Another title"
#' fs_signal_silent_changes(old, new)
fs_signal_silent_changes <- function(old, new, corrected = character()) {
  check_args()
  check_corpus(old)
  check_corpus(new)
  ids <- intersect(old$works$work_id, new$works$work_id)
  value <- function(x, col) {
    v <- plain_text(x$works[[col]][match(ids, x$works$work_id)])
    sub("^(retracted|withdrawn)( article| paper| chapter)? ", "", ifelse(is.na(v), "", v))
  }
  sets <- function(x, table, col) {
    d <- x[[table]][!is.na(x[[table]][[col]]), , drop = FALSE]
    lapply(split(d[[col]], factor(d$work_id, ids)), unique)
  }
  # In words, what was added to and removed from each set; "" if nothing.
  difference <- function(table, col, what) {
    a <- sets(old, table, col)
    b <- sets(new, table, col)
    added <- lengths(Map(setdiff, b, a))
    removed <- lengths(Map(setdiff, a, b))
    ifelse(added + removed > 0, sprintf("%s: %d added, %d removed", what, added, removed), "")
  }
  changes <- cbind(
    ifelse(value(old, "title") != value(new, "title"), "title", ""),
    ifelse(value(old, "abstract") != value(new, "abstract"), "abstract", ""),
    difference("authorships", "author_id", "authors"),
    difference("references", "cited_id", "references")
  )
  dim(changes) <- c(length(ids), 4L)
  k <- rowSums(changes != "")
  i <- which(k > 0)
  signal_frame(
    "silent_changes", "1.0.0", "work", ids[i], new$works$title[match(ids[i], new$works$work_id)],
    observed = k[i], statistic = k[i], n = k[i], flagged = !ids[i] %in% as.character(corrected),
    detail = vapply(i, function(j) paste(changes[j, changes[j, ] != ""], collapse = "; "), ""),
    alternatives = c("Databases reprocess their records and merge authors.",
                     "The article may carry a correction notice that is not in the data.",
                     "Early versions are replaced by the final one.")
  )
}

#' Authors who cite each other
#'
#' Finds pairs of authors who cite each other far more than the rest: each
#' gives at least `min_flow` references to the other, which are at least
#' `min_share` of all references to authors in the corpus. Works they sign
#' together are left out. This signal concerns individuals, so it only runs
#' with `include_individuals = TRUE`, and its results must not be published as
#' a list of names.
#'
#' @inheritParams fs_signal_productivity
#' @param min_flow Minimum number of references in each direction.
#' @param min_share Minimum share of each author's references.
#' @param max_authors Works with more authors are left out.
#' @return An `fs_signals` data frame with one row per pair who cite each
#'   other.
#' @family signals
#' @export
#' @examples
#' s <- fs_signal_author_citations(fs_simulate(seed = 1), include_individuals = TRUE)
#' s[s$flagged, c("unit_id", "observed", "detail")]
fs_signal_author_citations <- function(corpus, include_individuals = FALSE, min_flow = 5, min_share = 0.1,
                                       max_authors = 20) {
  check_args()
  check_corpus(corpus)
  check_individuals(include_individuals)
  a <- unique(corpus$authorships[!is.na(corpus$authorships$author_id), c("work_id", "author_id"), drop = FALSE])
  a <- a[a$work_id %in% names(which(table(a$work_id) <= max_authors)), , drop = FALSE]
  refs <- unique(corpus$references[, c("work_id", "cited_id")])
  d <- merge(refs, stats::setNames(a, c("work_id", "from")), by = "work_id")
  d <- merge(d, stats::setNames(a, c("cited_id", "to")), by = "cited_id")
  joint <- paste(d$work_id, d$to) %in% paste(a$work_id, a$author_id) |
    paste(d$cited_id, d$from) %in% paste(a$work_id, a$author_id)
  d <- d[!joint, , drop = FALSE]
  empty <- signal_frame("author_citations", "1.0.0", character(), character())
  if (!nrow(d)) return(empty)
  given <- table(d$from)
  id <- sort(unique(c(d$from, d$to)), method = "radix")
  from <- match(d$from, id)
  to <- match(d$to, id)
  code <- from * (length(id) + 1) + to
  first <- which(!duplicated(code))
  n <- tabulate(match(code, code[first]), length(first))
  f <- data.frame(from = d$from[first], to = d$to[first], n = n,
                  back = n[match(to[first] * (length(id) + 1) + from[first], code[first])], stringsAsFactors = FALSE)
  f <- f[!is.na(f$back) & f$from < f$to, , drop = FALSE]
  if (!nrow(f)) return(empty)
  least <- pmin(f$n, f$back)
  share <- pmin(f$n / as.numeric(given[f$from]), f$back / as.numeric(given[f$to]))
  signal_frame(
    "author_citations", "1.0.0", "author_pair", paste(f$from, f$to, sep = "<->"),
    observed = least, statistic = share, n = f$n + f$back, flagged = least >= min_flow & share >= min_share,
    detail = sprintf("%d references one way and %d the other", f$n, f$back),
    alternatives = c("Few people work on some topics, and they cite each other.",
                     "Open scientific debates produce mutual citations.",
                     "Former co-authors and members of one school build on each other's work.")
  )
}

check_individuals <- function(include_individuals) {
  if (!isTRUE(include_individuals)) {
    stop("This analysis concerns individual researchers. Set `include_individuals = TRUE` to compute it, ",
         "and do not publish its results as a list of names.", call. = FALSE)
  }
}
