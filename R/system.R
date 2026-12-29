#' Collect clinical trial registrations
#'
#' Gets the registration of clinical trials from ClinicalTrials.gov, for
#' [fs_signal_trials()].
#'
#' @param ids Identifiers such as `"NCT04280705"`.
#' @return A data frame with one row per trial found: `trial_id`, `title`,
#'   `status`, `registered`, `start`, `completion` and `results` (dates),
#'   `enrolment` and `outcomes` (registered primary outcomes, separated by
#'   `" | "`).
#' @export
#' @examples
#' \donttest{
#' if (curl::has_internet()) try(fs_collect_trials("NCT04280705"))
#' }
fs_collect_trials <- function(ids) {
  check_args()
  ids <- unique(toupper(trimws(as.character(ids))))
  bad <- ids[!grepl("^NCT[0-9]{8}$", ids)]
  if (!length(ids) || length(bad)) {
    stop("`ids` must be ClinicalTrials.gov identifiers such as \"NCT04280705\"",
         if (length(bad)) paste0("; not valid: ", paste(utils::head(bad, 5), collapse = ", ")), ".", call. = FALSE)
  }
  parts <- lapply(split(ids, ceiling(seq_along(ids) / 100)), function(chunk) {
    json <- get_json(paste0("https://clinicaltrials.gov/api/v2/studies?pageSize=100&filter.ids=",
                            paste(chunk, collapse = "%7C")))
    do.call(rbind, lapply(json$studies, trial_row))
  })
  out <- do.call(rbind, unname(parts))
  if (is.null(out)) stop("None of the trials was found.", call. = FALSE)
  lost <- setdiff(ids, out$trial_id)
  if (length(lost)) warning("Not found: ", paste(lost, collapse = ", "), call. = FALSE)
  out
}

trial_row <- function(study) {
  p <- study$protocolSection
  s <- p$statusModule
  data.frame(
    trial_id = na_chr(p$identificationModule$nctId), title = na_chr(p$identificationModule$briefTitle),
    status = na_chr(s$overallStatus), registered = late_date(na_chr(s$studyFirstSubmitDate)),
    start = late_date(na_chr(s$startDateStruct$date)), completion = late_date(na_chr(s$primaryCompletionDateStruct$date)),
    results = late_date(na_chr(s$resultsFirstSubmitDate)), enrolment = na_int(p$designModule$enrollmentInfo$count),
    outcomes = na_chr(paste(vapply(p$outcomesModule$primaryOutcomes, function(o) na_chr(o$measure), ""), collapse = " | ")),
    stringsAsFactors = FALSE)
}

# Registries give some dates as year and month; the last day is the most
# favourable reading for the trial.
late_date <- function(x) {
  if (inherits(x, c("Date", "POSIXt"))) return(as.Date(x))
  x <- as.character(x)
  month <- grepl("^[0-9]{4}-[0-9]{2}$", x)
  out <- as_date(ifelse(month, paste0(x, "-28"), x))
  # Four days after the 28th is always in the next month.
  following <- out[month] + 4
  out[month] <- following - as.integer(format(following, "%d"))
  out
}

#' Clinical trials
#'
#' Compares the registration of clinical trials with what should have happened:
#' registration before the first participant, results posted within a year of
#' completion and, if you supply the outcomes that the article reports, the
#' same primary outcomes.
#'
#' Missing results are reported but do not flag a trial by themselves: most
#' trials publish them elsewhere or not at all, so they single out nobody.
#'
#' @param trials A data frame such as that of [fs_collect_trials()]; it needs
#'   `trial_id`, `registered`, `start`, `completion` and `results`.
#' @param reported Optional data frame with columns `trial_id` and `outcome`:
#'   the primary outcomes reported in the articles, one per row.
#' @param grace_days Days after the start in which registration is not
#'   considered late.
#' @param results_days Days allowed to post the results.
#' @param today Date of the examination.
#' @return An `fs_signals` data frame with one row per trial; `observed` is the
#'   number of departures.
#' @family signals beyond articles
#' @export
#' @examples
#' trials <- data.frame(trial_id = c("T1", "T2"), title = c("Trial one", "Trial two"),
#'                      registered = c("2020-01-10", "2021-06-01"),
#'                      start = c("2020-02-01", "2020-03-01"),
#'                      completion = c("2021-01-01", "2021-05-01"), results = c("2021-09-01", NA),
#'                      outcomes = c("Mortality at 28 days", "Pain score at 6 weeks"))
#' reported <- data.frame(trial_id = "T1", outcome = "Length of hospital stay")
#' s <- fs_signal_trials(trials, reported, today = as.Date("2026-01-01"))
#' s[, c("unit_id", "flagged", "detail")]
fs_signal_trials <- function(trials, reported = NULL, grace_days = 30, results_days = 365, today = Sys.Date()) {
  check_args()
  need_table(trials, c("trial_id", "registered", "start", "completion", "results"), "trials")
  if (!is.null(reported)) need_table(reported, c("trial_id", "outcome"), "reported")
  if (length(today) != 1L || is.na(as_date(today))) stop("`today` must be a date.", call. = FALSE)
  today <- as_date(today)
  id <- as.character(trials$trial_id)
  if (anyNA(id) || anyDuplicated(id)) stop("`trials$trial_id` must be unique and complete.", call. = FALSE)
  late <- as.numeric(late_date(trials$registered) - late_date(trials$start))
  waiting <- as.numeric(as.Date(today) - late_date(trials$completion))
  no_results <- is.na(late_date(trials$results)) & waiting > results_days
  status <- if (is.null(trials$status)) rep(NA_character_, length(id)) else trials$status
  no_results[toupper(status) %in% "WITHDRAWN"] <- FALSE
  new_outcomes <- vapply(seq_along(id), function(i) {
    said <- reported$outcome[as.character(reported$trial_id) == id[i]]
    said <- said[!is.na(said) & nzchar(said)]
    if (!length(said) || is.null(trials$outcomes) || !nzchar(trimws(trials$outcomes[i])) || is.na(trials$outcomes[i])) return(0L)
    planned <- strsplit(trials$outcomes[i], " | ", fixed = TRUE)[[1]]
    same <- vapply(said, function(o) max(vapply(planned, text_similarity, 0, b = o)), 0)
    sum(same < 0.5)
  }, 0L)
  departures <- cbind(
    ifelse((late > grace_days) %in% TRUE, sprintf("registered %.0f days after the start", late), ""),
    ifelse(no_results %in% TRUE, sprintf("no results %.0f days after completion", waiting), ""),
    ifelse(new_outcomes > 0, sprintf("%d reported primary outcome(s) not registered", new_outcomes), "")
  )
  dim(departures) <- c(length(id), 3L)
  k <- rowSums(departures != "")
  signal_frame(
    "trials", "1.0.0", "trial", id, if (is.null(trials$title)) NA_character_ else trials$title,
    observed = k, expected = 0, statistic = k, n = 1L, flagged = (late > grace_days) %in% TRUE | new_outcomes > 0,
    detail = apply(departures, 1, function(d) if (any(d != "")) paste(d[d != ""], collapse = "; ") else NA_character_),
    alternatives = c("The trial may be registered earlier in another registry.",
                     "Results may be published in an article and not posted in the registry, and not all trials must post them.",
                     "Outcomes can change for good reasons that the article explains, or be worded in another way.")
  )
}

# Similarity of two short texts from 0 to 1 (Dice, pairs of letters).
text_similarity <- function(a, b) {
  pairs <- function(x) {
    x <- gsub(" ", "", plain_text(x), fixed = TRUE)
    if (nchar(x) < 2) return(x)
    unique(substring(x, 1:(nchar(x) - 1), 2:nchar(x)))
  }
  a <- pairs(a)
  b <- pairs(b)
  2 * length(intersect(a, b)) / (length(a) + length(b))
}

need_table <- function(x, columns, name) {
  if (!is.data.frame(x)) stop("`", name, "` must be a data frame.", call. = FALSE)
  missing <- setdiff(columns, names(x))
  if (length(missing)) stop("`", name, "` lacks column(s): ", paste(missing, collapse = ", "), ".", call. = FALSE)
}

#' Funding acknowledgements
#'
#' Looks for grants that are acknowledged by many works whose authors have
#' nothing to do with each other, and for works published before their grant
#' began. Grant numbers are copied between unrelated manuscripts to look
#' respectable or to justify a project.
#'
#' @inheritParams fs_signal_retractions
#' @param awards A data frame with columns `work_id` and `award_id` and,
#'   optionally, `funder` and `start` (date or year in which the grant began).
#' @details
#' Databases often hold pieces of numbers and names of programmes, such as
#' `"H2020"` or `"2019/"`. An identifier with fewer than four digits, or that is
#' part of two or more longer ones of the same funder, is not judged (`flagged`
#' is `NA`).
#'
#' @param min_works Minimum number of works that acknowledge a grant.
#' @param min_groups Minimum number of groups of authors with no member in
#'   common.
#' @return An `fs_signals` data frame with one row per grant and one per work
#'   that precedes its grant.
#' @family signals beyond articles
#' @export
#' @examples
#' x <- fs_simulate(seed = 1)
#' awards <- data.frame(work_id = x$works$work_id[1:8],
#'                      award_id = rep(c("AB-10001", "AB-10002"), c(6, 2)))
#' fs_signal_awards(x, awards)[, c("unit_id", "flagged", "detail")]
fs_signal_awards <- function(corpus, awards, min_works = 5, min_groups = 4) {
  check_args()
  check_corpus(corpus)
  need_table(awards, c("work_id", "award_id"), "awards")
  awards$work_id <- id_text(awards$work_id)
  awards$award_id <- toupper(trimws(id_text(awards$award_id)))
  awards <- awards[awards$work_id %in% corpus$works$work_id & !is.na(awards$award_id) & nzchar(awards$award_id), , drop = FALSE]
  alts <- c("Large programmes, infrastructures and core facilities fund many independent groups.",
            "A number may be a call or an institutional code, not a single grant.",
            "Authors without identifiers, or with several, look unrelated.")
  funder <- if (is.null(awards$funder)) rep("", nrow(awards)) else ifelse(is.na(awards$funder), "", as.character(awards$funder))
  key <- trimws(paste(funder, awards$award_id))
  by_award <- lapply(split(awards$work_id, key), unique)
  au <- corpus$authorships[!is.na(corpus$authorships$author_id), c("work_id", "author_id"), drop = FALSE]
  authors <- split(au$author_id, au$work_id)
  groups <- vapply(by_award, function(w) {
    a <- authors[intersect(w, names(authors))]
    if (length(a) < 2) return(if (length(a)) 1L else NA_integer_)
    a <- data.frame(work_id = rep(names(a), lengths(a)), author_id = unlist(a), stringsAsFactors = FALSE)
    nodes <- unique(c(paste("w", a$work_id), paste("a", a$author_id)))
    length(unique(components(nodes, paste("w", a$work_id), paste("a", a$author_id))))
  }, 0L)
  n <- lengths(by_award)
  first <- match(names(by_award), key)
  piece <- incomplete_award(awards$award_id[first], funder[first], n >= min_works)
  grants <- signal_frame(
    "awards", "1.1.0", "award", names(by_award), observed = unname(groups), statistic = unname(groups), n = unname(n),
    flagged = ifelse(piece, NA, unname(n >= min_works & groups >= min_groups)),
    detail = paste0(sprintf("acknowledged by %d works of %s unrelated group(s) of authors", n, ifelse(is.na(groups), "?", groups)),
                    ifelse(piece, "; it looks like part of a number or the name of a programme", "")),
    alternatives = alts)
  if (is.null(awards$start)) return(grants)
  start <- suppressWarnings(as.integer(substr(as.character(awards$start), 1, 4)))
  i <- match(awards$work_id, corpus$works$work_id)
  early <- which(corpus$works$year[i] < start)
  early <- early[!duplicated(awards$work_id[early])]
  bind_signals(grants, signal_frame(
    "awards", "1.1.0", "work", awards$work_id[early], corpus$works$title[i[early]],
    observed = corpus$works$year[i[early]], expected = start[early], n = 1L, flagged = TRUE,
    detail = sprintf("published in %d, before grant %s began in %d", corpus$works$year[i[early]],
                     awards$award_id[early], start[early]), alternatives = alts))
}

# Is it a piece of a number, or the name of a programme?
incomplete_award <- function(id, funder, judge) {
  few <- nchar(gsub("[^0-9]", "", id)) < 4
  inside <- rep(FALSE, length(id))
  for (i in split(seq_along(id), funder)) {
    ask <- i[judge[i] & !few[i]]
    inside[ask] <- vapply(id[ask], function(x) sum(grepl(x, id[i], fixed = TRUE)) > 2, NA)
  }
  few | inside
}

#' Institutions
#'
#' Compares institutions in three measures that react to the pressure of
#' rankings: the share of their works that were retracted, the share of their
#' authors who sign with another institution as well, and the growth of their
#' output in the last year.
#'
#' A share is flagged when chance alone would seldom give it (exact binomial
#' test against the share of the corpus). Because many institutions are compared
#' at once, the default confidence is high.
#'
#' @inheritParams fs_signal_retractions
#' @param min_works Institutions with fewer works are left out.
#' @param conf Confidence of the comparisons.
#' @param ratio Minimum growth relative to the rest of the corpus.
#' @return An `fs_signals` data frame with up to three rows per institution;
#'   `unit_id` is the institution and the measure.
#' @family signals beyond articles
#' @export
#' @examples
#' s <- fs_signal_institutions(fs_simulate(seed = 1))
#' head(s[, c("unit_id", "observed", "expected", "flagged")])
fs_signal_institutions <- function(corpus, min_works = 20, conf = 0.999, ratio = 3) {
  check_args()
  check_corpus(corpus)
  empty <- signal_frame("institutions", "1.0.0", character(), character())
  a <- corpus$authorships
  if (is.null(a$institution_name)) a$institution_name <- rep(NA_character_, nrow(a))
  a <- a[!is.na(a$institution_id), , drop = FALSE]
  i <- match(a$work_id, corpus$works$work_id)
  a <- a[!is.na(i) & !is_notice(corpus$works$type[i]), , drop = FALSE]
  if (!nrow(a)) return(empty)
  pair <- unique(a[, c("work_id", "institution_id")])
  size <- table(pair$institution_id)
  units <- names(size)[size >= min_works]
  if (!length(units)) return(empty)
  name <- a$institution_name[match(units, a$institution_id)]
  alts <- c("Hospitals and universities with much clinical research are more exposed to retractions and joint posts.",
            "Mergers and changes in how a database identifies institutions look like growth.",
            "One group, or one mass retraction, can account for the whole difference.")
  share <- function(measure, unit, hit, words) {
    ok <- !is.na(hit)
    n <- tabulate(match(unit[ok], units), length(units))
    k <- tabulate(match(unit[ok & hit], units), length(units))
    p0 <- mean(hit[ok])
    signal_frame("institutions", "1.0.0", "institution", paste(units, measure, sep = " | "), name, observed = k / n,
                 expected = p0, statistic = k / n, n = n, flagged = n >= min_works & above_chance(k, n, p0, conf),
                 detail = sprintf("%d of %d %s", k, n, words), alternatives = alts)
  }
  w <- corpus$works[match(pair$work_id, corpus$works$work_id), ]
  person <- unique(a[!is.na(a$author_id), c("work_id", "author_id", "institution_id"), drop = FALSE])
  key <- paste(person$work_id, person$author_id)
  year <- w$year
  last <- if (all(is.na(year))) NA else max(year, na.rm = TRUE)
  now <- tabulate(match(pair$institution_id[year %in% last], units), length(units))
  before <- tabulate(match(pair$institution_id[year %in% (last - 1L)], units), length(units))
  expected <- sum(year %in% last) / sum(year %in% (last - 1L))
  grown <- before > 0 & is.finite(expected)
  growth <- signal_frame(
    "institutions", "1.0.0", "institution", paste(units[grown], "growth", sep = " | ", recycle0 = TRUE), name[grown],
    observed = (now / before)[grown], expected = expected, statistic = (now / before)[grown] / expected, n = now[grown],
    flagged = if (isTRUE(corpus$provenance$sampled)) NA else ((now / before) / expected >= ratio & now >= min_works)[grown],
    detail = sprintf("%d works in %d, %d the year before", now[grown], as.integer(last), before[grown]), alternatives = alts)
  out <- bind_signals(share("retractions", pair$institution_id, w$is_retracted, "works retracted"),
               share("joint affiliations", person$institution_id, key %in% key[duplicated(key)], "signatures shared with another institution"),
               growth)
  sorted <- out[order(out$unit_id, method = "radix"), , drop = FALSE]
  rownames(sorted) <- NULL
  attr(sorted, "computed") <- attr(out, "computed")
  sorted
}

#' Journals that publish their own people
#'
#' `fs_signal_endogeny()` measures how much of a journal comes from its most
#' prolific author, a simple sign of favouritism that needs no other data
#' (Scanff and others, 2021). `fs_signal_boards()` uses lists of editorial
#' boards: it finds journals where board members sign clearly more than a
#' quarter of the works, the most that the Directory of Open Access Journals
#' (DOAJ) admits, and pairs of journals whose boards share many members. No person is
#' named.
#'
#' @inheritParams fs_signal_retractions
#' @param max_share Share of works signed by one author. A journal is flagged
#'   when the lower bound of the Wilson interval of its share is higher.
#' @return An `fs_signals` data frame with one row per journal and, for boards,
#'   one per pair of journals with members in common.
#' @references Scanff, A. and others (2021). A survey of biomedical journals to
#'   detect editorial bias and nepotistic behavior. *PLOS Biology*, 19(11),
#'   e3001133. \doi{10.1371/journal.pbio.3001133}
#' @family signals beyond articles
#' @export
#' @examples
#' x <- fs_simulate(seed = 1)
#' s <- fs_signal_endogeny(x)
#' s[s$flagged, c("unit_id", "detail")]
fs_signal_endogeny <- function(corpus, min_works = 30, max_share = 0.1, conf = 0.95) {
  check_args()
  check_corpus(corpus)
  check_share(max_share, "max_share")
  w <- corpus$works[!is.na(corpus$works$source_id) & !is_notice(corpus$works$type), , drop = FALSE]
  a <- unique(corpus$authorships[!is.na(corpus$authorships$author_id), c("work_id", "author_id"), drop = FALSE])
  a$source <- w$source_id[match(a$work_id, w$work_id)]
  a <- a[!is.na(a$source), , drop = FALSE]
  by_source <- split(a, a$source)
  n <- vapply(by_source, function(d) length(unique(d$work_id)), 0L, USE.NAMES = FALSE)
  top <- vapply(by_source, function(d) max(table(d$author_id)), 0L, USE.NAMES = FALSE)
  signal_frame(
    "endogeny", "1.0.0", "source", names(by_source), w$source_name[match(names(by_source), w$source_id)],
    observed = top / n, expected = if (length(n)) stats::median(top / n) else NA_real_, statistic = top / n, n = n,
    flagged = n >= min_works & wilson(top, n, conf)$lower > max_share,
    detail = sprintf("the most prolific author signs %d of %d works", top, n),
    alternatives = c("Editors and columnists sign editorials, news and regular sections.",
                     "Small specialties and journals of societies have few authors.",
                     "Common names can be merged under one identifier."))
}

#' @rdname fs_signal_endogeny
#' @param boards A data frame with columns `source_id` and `author_id`: the
#'   members of each editorial board, with the identifiers of the corpus.
#' @param max_board Highest acceptable share of works signed by board members.
#'   A journal is flagged when an exact test finds its share higher.
#' @param min_shared Minimum number of members that two boards share.
#' @export
#' @examples
#' boards <- data.frame(source_id = rep(c("S1", "S2"), each = 4),
#'                      author_id = sprintf("A%03d", c(1:4, 2:5)))
#' fs_signal_boards(x, boards)[, c("unit_id", "flagged", "detail")]
fs_signal_boards <- function(corpus, boards, min_works = 20, max_board = 0.25, min_shared = 3, conf = 0.99) {
  check_args()
  check_corpus(corpus)
  check_share(max_board, "max_board")
  need_table(boards, c("source_id", "author_id"), "boards")
  b <- data.frame(source = id_text(boards$source_id), author = id_text(boards$author_id), stringsAsFactors = FALSE)
  b <- unique(b[!is.na(b$source) & !is.na(b$author), , drop = FALSE])
  alts <- c("Large boards sign more works, and some boards have over a hundred members.",
            "Board members are chosen among the most active researchers of the field.",
            "Editors sign editorials, which count as works.",
            "Sister journals of one society or publisher share their board openly.")
  w <- corpus$works[corpus$works$source_id %in% b$source & !is_notice(corpus$works$type), , drop = FALSE]
  a <- corpus$authorships
  a$source <- w$source_id[match(a$work_id, w$work_id)]
  own <- unique(a$work_id[!is.na(a$source) & paste(a$source, a$author_id) %in% paste(b$source, b$author)])
  units <- sort(unique(w$source_id), method = "radix")
  n <- tabulate(match(w$source_id, units), length(units))
  k <- tabulate(match(w$source_id[w$work_id %in% own], units), length(units))
  # The share in the other journals is given for comparison only.
  p0 <- if (length(units) > 1) (sum(k) - k) / (sum(n) - n) else rep(NA_real_, length(units))
  size <- vapply(units, function(u) sum(b$source == u), 0L, USE.NAMES = FALSE)
  journals <- signal_frame(
    "boards", "1.1.0", "source", units, w$source_name[match(units, w$source_id)], observed = k / n, expected = p0,
    statistic = k / n, n = n, flagged = n >= min_works & above_chance(k, n, max_board, conf),
    detail = sprintf("the %d board members sign %d of %d works", size, k, n), alternatives = alts)
  members <- split(b$author, b$source)
  pairs <- if (length(members) > 1) utils::combn(names(members), 2, simplify = FALSE) else list()
  shared <- vapply(pairs, function(p) length(intersect(members[[p[1]]], members[[p[2]]])), 0L)
  small <- vapply(pairs, function(p) min(lengths(members[p])), 0L)
  keep <- shared > 0
  bind_signals(journals, signal_frame(
    "boards", "1.1.0", "source_pair", vapply(pairs[keep], paste, "", collapse = "<->"), observed = shared[keep],
    statistic = (shared / small)[keep], n = small[keep], flagged = shared[keep] >= min_shared,
    detail = sprintf("the boards share %d members; the smaller has %d", shared[keep], small[keep]), alternatives = alts))
}

#' Rings of journals
#'
#' Finds groups of three or more journals in which every one can be reached
#' from any other through flows of citations flagged by
#' [fs_signal_citation_stacking()]. In a ring no pair needs to cite each other
#' both ways, so looking at pairs is not enough.
#'
#' @inheritParams fs_signal_citation_stacking
#' @param min_journals Minimum size of a ring.
#' @return An `fs_signals` data frame with one row per ring.
#' @family signals
#' @export
#' @examples
#' fs_signal_citation_rings(fs_simulate(seed = 1))
fs_signal_citation_rings <- function(corpus, ratio = 3, min_flow = 10, min_journals = 3) {
  check_args()
  s <- fs_signal_citation_stacking(corpus, ratio = ratio, min_flow = min_flow)
  s <- s[s$unit_type == "source_pair" & s$flagged %in% TRUE, , drop = FALSE]
  if (!nrow(s)) return(signal_frame("citation_rings", "1.0.0", character(), character()))
  from <- sub("->.*$", "", s$unit_id)
  to <- sub("^.*->", "", s$unit_id)
  nodes <- sort(unique(c(from, to)), method = "radix")
  reach <- diag(length(nodes)) > 0
  reach[cbind(match(from, nodes), match(to, nodes))] <- TRUE
  repeat {
    further <- (reach %*% reach) > 0
    if (identical(further, reach)) break
    reach <- further
  }
  mutual <- reach & t(reach)
  rings <- unique(lapply(seq_along(nodes), function(i) nodes[mutual[i, ]]))
  rings <- rings[lengths(rings) >= min_journals]
  flow <- vapply(rings, function(r) sum(s$observed[from %in% r & to %in% r]), 0)
  name <- stats::setNames(corpus$works$source_name[match(nodes, corpus$works$source_id)], nodes)
  signal_frame(
    "citation_rings", "1.0.0", "source_group", vapply(rings, paste, "", collapse = " + "),
    vapply(rings, function(r) paste(name[r], collapse = " + "), ""), observed = flow, n = lengths(rings), flagged = TRUE,
    detail = sprintf("%d journals linked by %.0f references above expectation", lengths(rings), flow),
    alternatives = c("Journals of one narrow specialty form natural clusters.",
                     "Journals of one publisher or society recommend each other's articles.",
                     "The corpus may cover only part of the citing field."))
}

#' Words that suddenly spread
#'
#' Compares how many abstracts contain each word in one year with the years
#' before. Sudden changes in style across a whole literature reveal the spread
#' of chatbots, translators or templates (Kobak and others, 2025) without a
#' list of suspicious words that would soon be out of date. It describes the
#' corpus and says nothing about any single work.
#'
#' @inheritParams fs_signal_retractions
#' @param year Year examined; by default the last one.
#' @param ratio Minimum ratio to the average of the earlier years.
#' @param min_works Minimum number of works with the word in that year.
#' @param conf Confidence that the word at least doubled (exact test).
#' @return An `fs_signals` data frame with one row per word that at least
#'   doubled.
#' @references Kobak, D. and others (2025). Delving into LLM-assisted writing in
#'   biomedical publications through excess vocabulary. *Science Advances*,
#'   11(27). \doi{10.1126/sciadv.adt3813}
#' @family signals
#' @export
#' @examples
#' x <- fs_simulate(seed = 1)
#' late <- which(x$works$year == 2023)
#' x$works$abstract[late] <- paste(x$works$abstract[late], "delving")
#' fs_signal_excess_words(x)[, c("unit_id", "flagged", "detail")]
fs_signal_excess_words <- function(corpus, year = NULL, ratio = 3, min_works = 20, conf = 0.999) {
  check_args()
  check_corpus(corpus)
  w <- corpus$works[!is.na(corpus$works$abstract) & !is.na(corpus$works$year) & !is_notice(corpus$works$type), , drop = FALSE]
  empty <- signal_frame("excess_words", "1.0.0", character(), character())
  if (!nrow(w)) return(empty)
  year <- year %||% max(w$year)
  if (!is.numeric(year) || length(year) != 1L || !is.finite(year)) stop("`year` must be one year.", call. = FALSE)
  year <- as.integer(year)
  now <- w$year == year
  before <- w$year < year
  if (!any(now) || !any(before)) return(empty)
  words <- lapply(strsplit(plain_text(w$abstract), " ", fixed = TRUE), function(t) unique(t[nchar(t) > 2 & !grepl("[0-9]", t)]))
  counted <- table(unlist(words[now]))
  counted <- counted[counted >= min_works]
  if (!length(counted)) return(empty)
  earlier <- table(factor(unlist(words[before]), names(counted)))
  p1 <- as.numeric(counted) / sum(now)
  # Half a work more, so that new words have a finite ratio.
  p0 <- (as.numeric(earlier) + 0.5) / (sum(before) + 1)
  keep <- p1 / p0 >= 2
  total <- as.numeric(counted) + as.numeric(earlier)
  sure <- above_chance(as.numeric(counted), total, 2 * sum(now) / (2 * sum(now) + sum(before)), conf)
  signal_frame(
    "excess_words", "1.0.0", "word_year", paste(names(counted)[keep], year, sep = "@", recycle0 = TRUE), observed = p1[keep],
    expected = p0[keep], statistic = (p1 / p0)[keep], n = as.integer(counted)[keep], flagged = ((p1 / p0) >= ratio & sure)[keep],
    detail = sprintf("in %.1f%% of abstracts, %.1f%% in earlier years", 100 * p1[keep], 100 * p0[keep]),
    alternatives = c("New topics bring new words, such as the name of a disease or a method.",
                     "The mix of journals or subjects in the corpus may have changed.",
                     "Journals change the headings of their structured abstracts."))
}

#' Peer review reports
#'
#' Examines a set of review reports: reports that share long passages with
#' reports on other works, reports returned within `min_days`, and reports in
#' which the reviewer mostly asks for citations to their own work.
#'
#' @param reviews A data frame with columns `review_id`, `work_id` and `text`
#'   and, optionally, `invited` and `returned` (dates), `requested` (number of
#'   references the report asks to add) and `own` (how many of them are by the
#'   reviewer).
#' @details
#' Many journals make reviewers answer a form. Its questions would make all the
#' reports look alike, so three things are left out before comparing: questions
#' that appear in reports on several works, with their answer; passages present
#' in more than a tenth of the works, if they are at least ten; and the text
#' that you give as `form`.
#'
#' @param form Optional character vector with fixed texts of the journal, such
#'   as the questions and declarations of its form.
#' @param threshold Minimum similarity of two reports; see
#'   [fs_compare_texts()].
#' @param min_days Reports returned in fewer days are flagged.
#' @param min_own Minimum number of references to the reviewer's own work; they
#'   must also be at least half of those requested.
#' @return An `fs_signals` data frame with one row per report.
#' @family signals beyond articles
#' @export
#' @examples
#' same <- paste("The paper is interesting but the English must be polished and the authors",
#'               "should discuss recent literature on this important topic in the introduction")
#' reviews <- data.frame(review_id = 1:3, work_id = c("W1", "W2", "W3"),
#'                       text = c(same, paste("Dear editor.", same), "The control group is missing."),
#'                       requested = c(5, 0, 0), own = c(4, 0, 0))
#' fs_signal_reviews(reviews)[, c("unit_id", "flagged", "detail")]
fs_signal_reviews <- function(reviews, threshold = 0.2, min_days = 1, min_own = 3, form = NULL) {
  check_args()
  need_table(reviews, c("review_id", "work_id", "text"), "reviews")
  id <- id_text(reviews$review_id)
  if (anyNA(id) || anyDuplicated(id)) stop("`reviews$review_id` must be unique and complete.", call. = FALSE)
  n <- length(id)
  column <- function(name) if (is.null(reviews[[name]])) rep(NA, n) else reviews[[name]]
  text <- drop_questions(as.character(reviews$text), id_text(reviews$work_id))
  runs <- word_runs(text, 5, 15)
  by_work <- lapply(split(runs, id_text(reviews$work_id)), function(r) unique(unlist(r)))
  common <- table(unlist(by_work))
  fixed <- c(names(common)[common >= 10 & common > length(by_work) / 10], unlist(word_runs(as.character(form), 5, 1)))
  runs <- runs_outside(text, unique(fixed), 5, 15)
  p <- similar_pairs(runs, threshold)
  p <- p[!(reviews$work_id[p$a] == reviews$work_id[p$b]) %in% TRUE, , drop = FALSE]
  alike <- tabulate(c(p$a, p$b), n)
  days <- as.numeric(as_date(column("returned")) - as_date(column("invited")))
  own <- suppressWarnings(as.numeric(column("own")))
  requested <- suppressWarnings(as.numeric(column("requested")))
  notes <- cbind(
    ifelse(alike > 0, sprintf("shares passages with %d report(s) on other works", alike), ""),
    ifelse((days < min_days) %in% TRUE, sprintf("returned after %.0f days", days), ""),
    ifelse((own >= min_own & own >= requested / 2) %in% TRUE, sprintf("%.0f of %.0f requested references are the reviewer's", own, requested), "")
  )
  dim(notes) <- c(n, 3L)
  k <- rowSums(notes != "")
  signal_frame(
    "reviews", "1.1.0", "review", id, observed = k, expected = 0, statistic = k, n = 1L, flagged = k > 0,
    detail = apply(notes, 1, function(d) if (any(d != "")) paste(d[d != ""], collapse = "; ") else NA_character_),
    alternatives = c("Forms, checklists and journal instructions repeat in every report.",
                     "Reviewers reuse their own standard remarks without bad intention.",
                     "A specialist may be the author of the most relevant literature.",
                     "The date of the invitation may be that of a reminder or a second round."))
}

# Runs of words of what is left after taking out the fixed passages whole.
runs_outside <- function(texts, fixed, words, min_words) {
  lapply(strsplit(as.character(ifelse(is.na(texts), "", plain_text(texts))), " ", fixed = TRUE), function(t) {
    n <- length(t)
    if (n < max(words, min_words)) return(character())
    start <- seq_len(n - words + 1)
    run <- do.call(paste, lapply(seq_len(words), function(k) t[start + k - 1]))
    out <- rep(FALSE, n)
    for (k in seq_len(words)) out[which(run %in% fixed) + k - 1] <- TRUE
    if (sum(!out) < min_words) return(character())
    clean <- Reduce(`&`, lapply(seq_len(words), function(k) !out[start + k - 1]))
    unique(run[clean])
  })
}

# Removes the questions that reports on two or more works share, with answer.
drop_questions <- function(text, work) {
  text <- gsub("\\s+", " ", utf8(text))
  found <- regmatches(text, gregexpr("[^.?!]+[?]", text))
  found[is.na(text)] <- list(character())
  # The answer to the question before is not part of the next one.
  answer <- "^ *(Yes|No|Partly|Partially|Not applicable|N/?A)\\b[.,;]? *"
  found <- lapply(found, function(q) trimws(sub(answer, "", q)))
  each <- unique(data.frame(work = rep(work, lengths(found)), q = as.character(unlist(found)), stringsAsFactors = FALSE))
  shared <- unique(each$q[duplicated(each$q)])
  # Longest first, so that a question inside another does not break it.
  for (q in shared[order(-nchar(shared))]) text <- gsub(q, " \u00a6 ", text, fixed = TRUE)
  text <- gsub("\u00a6 +(Yes|No|Partly|Partially|Not applicable|N/?A)\\b[.,;]?", " ", text)
  gsub("\u00a6", " . ", text, fixed = TRUE)
}

#' Artificial attention
#'
#' Looks for works whose mentions in social media or news look organised: most
#' come from a few accounts, most appear on one day, or most repeat the same
#' text. A work is flagged when it shows at least two of the three.
#'
#' @param mentions A data frame with columns `work_id`, `account` and `date`
#'   and, optionally, `text`.
#' @param min_mentions Works with fewer mentions are left out.
#' @param share Share of the mentions that counts as "most".
#' @return An `fs_signals` data frame with one row per work.
#' @family signals beyond articles
#' @seealso [fs_trace_mentions()] for what the mentioned works are worth.
#' @export
#' @examples
#' m <- data.frame(work_id = "W1", account = rep(c("a", "b"), 15), date = "2024-05-01")
#' fs_signal_attention(m)[, c("unit_id", "flagged", "detail")]
fs_signal_attention <- function(mentions, min_mentions = 20, share = 0.5) {
  check_args()
  need_table(mentions, c("work_id", "account", "date"), "mentions")
  check_share(share, "share")
  m <- mentions[!is.na(mentions$work_id), , drop = FALSE]
  m$day <- as.character(as_date(m$date))
  by_work <- split(m, id_text(m$work_id))
  by_work <- by_work[vapply(by_work, nrow, 0L) >= min_mentions]
  n <- vapply(by_work, nrow, 0L, USE.NAMES = FALSE)
  top <- function(x, k = 1) {
    t <- sort(table(x), decreasing = TRUE)
    sum(utils::head(t, k)) / length(x)
  }
  few <- vapply(by_work, function(d) top(d$account, 3), 0, USE.NAMES = FALSE)
  day <- vapply(by_work, function(d) top(d$day), 0, USE.NAMES = FALSE)
  same <- vapply(by_work, function(d) if (is.null(d$text)) 0 else top(plain_text(gsub("https?://\\S+", "", d$text))), 0,
                 USE.NAMES = FALSE)
  k <- (few >= share) + (day >= share) + (same >= share)
  signal_frame(
    "attention", "1.0.0", "work", names(by_work), observed = k, statistic = k, n = n, flagged = k >= 2,
    detail = sprintf("%.0f%% from three accounts, %.0f%% on one day, %.0f%% with the same text", 100 * few, 100 * day, 100 * same),
    alternatives = c("Publishers, journals and automatic alerts repeat the title of every article.",
                     "A press release or an embargo concentrates the news on one day.",
                     "An author who explains the work in a thread produces many mentions."))
}
