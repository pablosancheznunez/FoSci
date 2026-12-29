# Signals of one family look at the same feature, so they do not count twice.
signal_families <- c(title_templates = "text", text_overlap = "text", tortured_phrases = "wording",
                     ai_text = "wording", shared_references = "references", sneaked_references = "references",
                     retracted_references = "references", open_data = "design", trust_markers = "statements",
                     review_times = "process", silent_changes = "process", affiliations = "authorship",
                     contacts = "authorship", awards = "funding", attention = "attention", pvalues = "numbers", means = "numbers")

#' Works on which several signals converge
#'
#' One signal says little about a work. This function gathers the flagged
#' works of a signal table and counts how many independent kinds of signal each
#' has: signals that look at the same feature, such as template titles and
#' overlapping abstracts, count once. Works with two or more kinds reach the
#' evidence level `pattern`, which is as far as a computation can go.
#'
#' @param signals An `fs_signals` data frame; only rows with `unit_type`
#'   `"work"` are used.
#' @return A data frame with one row per work, ordered by `work_id`: `work_id`,
#'   `title`, `signals`, `n_signals`, `n_kinds`, `evidence_level` and
#'   `alternatives`.
#' @export
#' @examples
#' p <- fs_converge(fs_signals(fs_simulate(seed = 1)))
#' p[p$evidence_level == "pattern", c("work_id", "signals")]
fs_converge <- function(signals) {
  check_args()
  if (!all(c("signal", "unit_type", "unit_id", "flagged") %in% names(signals))) {
    stop("`signals` must be an fs_signals data frame.", call. = FALSE)
  }
  f <- as.data.frame(signals)
  f <- f[f$unit_type == "work" & f$flagged %in% TRUE, , drop = FALSE]
  kind <- unname(signal_families[f$signal])
  f$kind <- ifelse(is.na(kind), f$signal, kind)
  by_work <- split(f, f$unit_id)
  text <- function(g) vapply(by_work, g, "", USE.NAMES = FALSE)
  n_kinds <- vapply(by_work, function(d) length(unique(d$kind)), 0L, USE.NAMES = FALSE)
  data.frame(
    work_id = as.character(names(by_work)), title = text(function(d) as.character(d$unit_label[1])),
    signals = text(function(d) paste(sort(unique(d$signal), method = "radix"), collapse = ", ")),
    n_signals = vapply(by_work, function(d) length(unique(d$signal)), 0L, USE.NAMES = FALSE),
    n_kinds = n_kinds, evidence_level = ifelse(n_kinds >= 2, "pattern", "signal"),
    alternatives = text(function(d) paste(unique(unlist(strsplit(d$alternatives, " | ", fixed = TRUE))), collapse = " | ")),
    stringsAsFactors = FALSE
  )
}

#' Networks
#'
#' Builds the network behind a signal, to see who is connected with whom.
#'
#' * `"citations"`: journals, linked by the references from one to another;
#' * `"institutions"`: institutions, linked by the works they sign together;
#' * `"coauthors"`: authors, linked by the works they sign together. It
#'   concerns individuals and needs `include_individuals = TRUE`.
#'
#' @inheritParams fs_signal_productivity
#' @param type Which network; see above.
#' @param min_weight Links with fewer references or works are left out.
#' @param max_members Works with more authors or institutions are left out.
#' @return A list with two data frames ready for 'Gephi' or 'igraph': `nodes`
#'   (`id`, `label`, `works`, `component`) and `edges` (`from`, `to`,
#'   `weight`). `component` numbers the groups of connected nodes.
#' @export
#' @examples
#' net <- fs_network(fs_simulate(seed = 1), "citations", min_weight = 60)
#' net$edges
fs_network <- function(corpus, type = c("citations", "institutions", "coauthors"), min_weight = 1,
                       max_members = 50, include_individuals = FALSE) {
  check_args()
  check_corpus(corpus)
  type <- match.arg(type)
  if (type == "coauthors") check_individuals(include_individuals)
  w <- corpus$works
  if (type == "citations") {
    members <- unique(data.frame(work = w$work_id, id = w$source_id, label = w$source_name, stringsAsFactors = FALSE))
    refs <- unique(corpus$references[, c("work_id", "cited_id")])
    links <- data.frame(from = w$source_id[match(refs$work_id, w$work_id)],
                        to = w$source_id[match(refs$cited_id, w$work_id)], stringsAsFactors = FALSE)
    links <- links[!is.na(links$from) & !is.na(links$to) & links$from != links$to, , drop = FALSE]
  } else {
    a <- corpus$authorships
    id <- if (type == "coauthors") a$author_id else a$institution_id
    label <- if (type == "coauthors") a$author_name else a$ror
    members <- data.frame(work = a$work_id, id = id, label = label, stringsAsFactors = FALSE)
    members <- members[!duplicated(members[c("work", "id")]), , drop = FALSE]
    teams <- split(members$id[!is.na(members$id)], members$work[!is.na(members$id)])
    teams <- teams[lengths(teams) > 1 & lengths(teams) <= max_members]
    links <- do.call(rbind, lapply(unname(teams), function(m) t(utils::combn(sort(m, method = "radix"), 2))))
    links <- if (is.null(links)) data.frame(from = character(), to = character()) else
      data.frame(from = links[, 1], to = links[, 2], stringsAsFactors = FALSE)
  }
  members <- members[!is.na(members$id), , drop = FALSE]
  edges <- if (nrow(links)) stats::aggregate(list(weight = rep(1L, nrow(links))), links, sum) else
    data.frame(from = character(), to = character(), weight = integer())
  edges <- edges[edges$weight >= min_weight, , drop = FALSE]
  edges <- edges[order(edges$from, edges$to, method = "radix"), , drop = FALSE]
  rownames(edges) <- NULL
  id <- sort(unique(members$id), method = "radix")
  group <- components(id, edges$from, edges$to)
  nodes <- data.frame(id = id, label = members$label[match(id, members$id)],
                      works = tabulate(match(members$id, id), length(id)),
                      component = match(group, unique(group)), stringsAsFactors = FALSE)
  list(nodes = nodes, edges = edges)
}

#' Follow questionable works outside science
#'
#' Research of doubtful quality is sometimes used to give a claim the look of
#' science. This function joins a list of mentions of scientific works in
#' news, policy documents or social media with what is known about those works.
#' It shows which mentions rest on works with notices or signals. It does not
#' judge the intention of whoever mentions them.
#'
#' @inheritParams fs_signal_retractions
#' @param mentions A data frame with a column `work_id` or `doi`, and any
#'   others, for example `outlet`, `url` and `date`.
#' @param signals Optional `fs_signals` data frame.
#' @param retractions Optional result of [fs_link_retractions()].
#' @return `mentions` with the columns `work_id`, `title`, `signals`, `notice`,
#'   `notice_reasons`, `after_notice` (whether the mention is later than the
#'   notice, when `mentions` has a column `date`) and `evidence_level` (missing
#'   when nothing is known against the work).
#' @export
#' @examples
#' x <- fs_simulate(seed = 1)
#' rw <- fs_read_retraction_watch(system.file("extdata", "retraction_watch_example.csv",
#'                                            package = "FoSci"))
#' m <- data.frame(doi = c("10.9999/sim.t1", "10.9999/sim.7"), outlet = c("Blog A", "Report B"),
#'                 date = c("2024-06-01", "2023-02-01"))
#' fs_trace_mentions(x, m, fs_signals(x), fs_link_retractions(x, rw))
fs_trace_mentions <- function(corpus, mentions, signals = NULL, retractions = NULL) {
  check_args()
  check_corpus(corpus)
  if (!is.data.frame(mentions) || !any(c("work_id", "doi") %in% names(mentions))) {
    stop("`mentions` needs a column `work_id` or `doi`.", call. = FALSE)
  }
  if (!is.null(retractions)) need_table(retractions, c("work_id", "nature", "reasons"), "retractions")
  w <- corpus$works
  n <- nrow(mentions)
  i <- if ("work_id" %in% names(mentions)) match(id_text(mentions$work_id), w$work_id) else rep(NA_integer_, n)
  if ("doi" %in% names(mentions)) {
    doi <- clean_doi(mentions$doi)
    i <- ifelse(is.na(i) & !is.na(doi), match(doi, w$doi), i)
  }
  out <- mentions
  out$work_id <- w$work_id[i]
  out$title <- w$title[i]
  out$signals <- rep(NA_character_, n)
  level <- rep(NA_character_, n)
  if (!is.null(signals)) {
    p <- fs_converge(signals)
    j <- match(out$work_id, p$work_id)
    out$signals <- p$signals[j]
    level <- p$evidence_level[j]
  }
  out$notice <- out$notice_reasons <- rep(NA_character_, n)
  out$after_notice <- rep(NA, n)
  if (!is.null(retractions)) {
    r <- retractions[order(retractions$work_id, retractions$nature != "Retraction", method = "radix"), , drop = FALSE]
    j <- match(out$work_id, r$work_id)
    out$notice <- r$nature[j]
    out$notice_reasons <- r$reasons[j]
    if ("date" %in% names(mentions)) out$after_notice <- as_date(mentions$date) > notice_date(r$retraction_date[j])
    level <- ifelse(is.na(j), level, r$evidence_level[j])
  }
  out$evidence_level <- level
  out
}

#' What FoSci can and cannot find
#'
#' A table of the threats to the scholarly record that forensic scientometrics
#' studies, with the functions that look for traces of each, the data they need
#' and what they miss.
#'
#' @return A data frame with columns `area` (the part of the research system),
#'   `threat`, `functions`, `needs` and `limits`.
#' @references The threats to publications follow the Forensic Scientometrics
#'   portal, <https://fo-sci.org/>; the other areas are an extension of it.
#' @export
#' @examples
#' fs_threats()[, c("area", "threat", "functions")]
fs_threats <- function() extdata_csv("threats.csv")
