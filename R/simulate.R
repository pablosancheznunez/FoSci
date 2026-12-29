#' Simulated corpus with known outcomes
#'
#' Generates a synthetic corpus with planted cases, so that every signal can be
#' checked against a known truth ([fs_validate()]). All journals, authors,
#' titles and abstracts are fictitious. Planted cases:
#'
#' * journal `S3` has a retraction rate of about 30 % (corpus about 1 %);
#' * journals `S7` and `S8` cite each other far above expectation;
#' * twelve works share a template title, four of them with tortured phrases;
#' * four further works contain tortured phrases;
#' * author `A999` publishes 30 works in 2022;
#' * three works share most of their abstract and four their references;
#' * two works contain text left by a chatbot;
#' * five works are association studies of the same open dataset;
#' * journal `S9` grows from 8 to 45 works in one year;
#' * journal `S10` has the name of `S1` and an impossible ISSN;
#' * journal `S2` accepts most works within three weeks, and two works are
#'   accepted in three days;
#' * one work has an author with six institutions, three works by different
#'   authors have the same contact address, and five lack most declarations;
#' * authors `A901` and `A902` cite each other;
#' * one author signs 17 of the 53 works of journal `S9`.
#'
#' @param seed Random seed; the same seed always gives the same corpus.
#' @param n_works Number of ordinary works, at least 200 (planted works are
#'   added).
#' @return An `fs_corpus` with provenance `simulated = TRUE` and an attribute
#'   `"truth"`: a data frame with columns `signal`, `unit_type` and `unit_id`
#'   listing the planted positives.
#' @export
#' @examples
#' x <- fs_simulate(seed = 1)
#' attr(x, "truth")
fs_simulate <- function(seed = 1, n_works = 400) {
  check_args()
  if (!is.numeric(n_works) || length(n_works) != 1L || is.na(n_works) || n_works < 200 || n_works > 8000) {
    stop("`n_works` must be from 200, so that the planted cases stand out, to 8000.", call. = FALSE)
  }
  if (!is.numeric(seed) || length(seed) != 1L || is.na(seed)) stop("`seed` must be a number.", call. = FALSE)
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv())
  on.exit(if (is.null(old)) rm(".Random.seed", envir = globalenv()) else assign(".Random.seed", old, envir = globalenv()))
  set.seed(seed)

  words <- c("adaptive", "analysis", "bacterial", "behaviour", "cellular", "climate", "cohort",
             "coastal", "cognitive", "dynamics", "ecology", "electron", "emission", "enzyme",
             "evolution", "fluid", "forest", "genetic", "glacier", "growth", "habitat", "immune",
             "inflammation", "isotope", "kinetics", "language", "lattice", "learning", "lipid",
             "magnetic", "membrane", "metabolic", "microbial", "migration", "molecular", "neural",
             "nitrogen", "ocean", "optical", "oxidative", "particle", "pathway", "plasma", "polymer",
             "population", "protein", "quantum", "receptor", "regional", "resistance", "river",
             "rural", "sediment", "signalling", "soil", "spectral", "stress", "surface", "synthesis",
             "thermal", "tissue", "transport", "tumour", "urban", "vascular", "viral", "wetland")
  n_src <- 8
  sources <- paste0("S", seq_len(n_src))
  ids <- sprintf("W%04d", seq_len(n_works))
  works <- data.frame(
    work_id = ids, doi = paste0("10.9999/sim.", seq_len(n_works)),
    title = vapply(seq_len(n_works), function(i) {
      t <- paste(sample(words, 7), collapse = " ")
      paste0(toupper(substr(t, 1, 1)), substring(t, 2))
    }, ""),
    abstract = NA_character_, year = sample(2018:2023, n_works, replace = TRUE), type = "article",
    source_id = sample(sources, n_works, replace = TRUE), stringsAsFactors = FALSE
  )
  works$abstract <- vapply(seq_len(n_works), function(i) paste(sample(words, 25, replace = TRUE), collapse = " "), "")
  works$is_retracted <- stats::runif(n_works) < 0.01
  s3 <- works$source_id == "S3"
  works$is_retracted[s3] <- stats::runif(sum(s3)) < 0.30

  # Template titles: one frame, three slots.
  n_tpl <- 12
  tpl <- data.frame(
    work_id = sprintf("W9%03d", seq_len(n_tpl)), doi = paste0("10.9999/sim.t", seq_len(n_tpl)),
    title = sprintf("Research on the application of %s algorithm in %s management based on %s model",
                    sample(c("improved genetic", "fuzzy clustering", "neural network", "particle swarm"), n_tpl, TRUE),
                    sample(c("hospital", "enterprise", "supply chain", "smart city", "campus", "energy"), n_tpl, TRUE),
                    sample(c("big data", "cloud", "edge computing", "internet of things"), n_tpl, TRUE)),
    abstract = vapply(seq_len(n_tpl), function(i) paste(sample(words, 25, replace = TRUE), collapse = " "), ""),
    year = sample(2021:2023, n_tpl, TRUE), type = "article",
    source_id = sample(c("S5", "S6"), n_tpl, TRUE), is_retracted = FALSE, stringsAsFactors = FALSE
  )
  phrases <- fs_tortured_phrases()$tortured
  tpl$abstract[1:4] <- paste(tpl$abstract[1:4], "using", sample(phrases, 4), "methods")
  tpl$is_retracted[1:2] <- TRUE
  extra <- sample(which(!s3), 4)
  works$abstract[extra] <- paste(works$abstract[extra], "with", sample(phrases, 4))
  works <- rbind(works, tpl)
  works$source_name <- paste("Journal", works$source_id)
  works$publisher <- ifelse(works$source_id %in% c("S1", "S2", "S3", "S4"), "Publisher P1", "Publisher P2")
  works$cited_by_count <- stats::rpois(nrow(works), 8)
  works <- works[, corpus_columns$works]

  # Authorships: three authors per work; A999 on 30 works of 2022.
  authors <- sprintf("A%03d", 1:300)
  authorships <- do.call(rbind, lapply(works$work_id, function(w) {
    data.frame(work_id = w, author_id = sample(authors, 3), position = c("first", "middle", "last"),
               stringsAsFactors = FALSE)
  }))
  y2022 <- works$work_id[works$year == 2022 & !startsWith(works$work_id, "W9")]
  burst <- sample(y2022, min(30, length(y2022)))
  authorships$author_id[authorships$work_id %in% burst & authorships$position == "last"] <- "A999"
  authorships$author_name <- paste("Author", authorships$author_id)
  authorships$institution_id <- paste0("I", sample(1:40, nrow(authorships), TRUE))
  authorships$ror <- NA_character_
  authorships$country_code <- sample(c("ES", "FR", "DE", "BR", "CN", "IN", "US", "NG"), nrow(authorships), TRUE)
  authorships <- authorships[, corpus_columns$authorships]

  # References: 15 per work; S7 and S8 cite each other heavily.
  references <- do.call(rbind, lapply(seq_len(nrow(works)), function(i) {
    src <- works$source_id[i]
    pool <- works$work_id[-i]
    if (src %in% c("S7", "S8")) {
      other <- works$work_id[works$source_id == setdiff(c("S7", "S8"), src)]
      cited <- c(sample(other, 9, replace = length(other) < 9), sample(pool, 6))
    } else {
      cited <- sample(pool, 15)
    }
    data.frame(work_id = works$work_id[i], cited_id = unique(cited), stringsAsFactors = FALSE)
  }))

  more <- plant_more(works, authorships, references, words, authors)
  works <- more$works
  authorships <- more$authorships
  references <- more$references

  truth <- rbind(
    more$truth,
    data.frame(signal = "retractions", unit_type = "source", unit_id = "S3"),
    data.frame(signal = "citation_stacking", unit_type = "source_pair", unit_id = c("S7->S8", "S8->S7")),
    data.frame(signal = "title_templates", unit_type = "work", unit_id = tpl$work_id),
    data.frame(signal = "tortured_phrases", unit_type = "work", unit_id = c(tpl$work_id[1:4], works$work_id[extra])),
    data.frame(signal = "productivity", unit_type = "author_year", unit_id = c("A950@2022", "A999@2022"))
  )
  corpus <- fs_corpus(works, authorships, references,
                      provenance = list(source = "fs_simulate", seed = seed, simulated = TRUE))
  attr(corpus, "truth") <- truth
  corpus
}

# The planted cases of the signals added in version 0.2.0. They are drawn after
# everything else, so the rest of the corpus is the same as in version 0.1.0.
plant_more <- function(works, authorships, references, words, authors) {
  n_ordinary <- nrow(works)
  text <- function(n) paste(sample(words, n, replace = TRUE), collapse = " ")
  title <- function() {
    t <- paste(sample(words, 7), collapse = " ")
    paste0(toupper(substr(t, 1, 1)), substring(t, 2))
  }
  new_works <- function(prefix, n, source, year = NULL) {
    data.frame(work_id = sprintf("W9%d%02d", prefix, seq_len(n)), doi = sprintf("10.9999/sim.%d.%d", prefix, seq_len(n)),
               title = vapply(seq_len(n), function(i) title(), ""),
               abstract = vapply(seq_len(n), function(i) text(40), ""),
               year = year %||% sample(2018:2023, n, TRUE), type = "article",
               source_id = rep_len(source, n), source_name = paste("Journal", rep_len(source, n)),
               publisher = "Publisher P1", is_retracted = FALSE, cited_by_count = 5L, stringsAsFactors = FALSE)
  }
  overlap <- new_works(1, 3, c("S1", "S2", "S4"))
  shared <- text(60)
  overlap$abstract <- vapply(1:3, function(i) paste(shared, text(8)), "")
  same_refs <- new_works(2, 4, c("S4", "S5", "S6", "S1"))
  chatbot <- new_works(3, 2, c("S5", "S6"))
  chatbot$abstract <- paste(chatbot$abstract, c("As an AI language model, I cannot", "Regenerate response"))
  open_data <- new_works(4, 5, c("S4", "S5", "S6", "S1", "S2"))
  open_data$title <- c("Association between dietary zinc and hearing loss in adults",
                       "Nonlinear relationship of the triglyceride index with kidney stones",
                       "Is sleep duration associated with gallstones? A cross-sectional study",
                       "Links between urinary metals and depressive symptoms among women",
                       "Correlation of vitamin K intake with periodontitis: a population survey")
  open_data$abstract <- paste("We used data from NHANES 2007-2018.", open_data$abstract)
  growth <- new_works(5, 53, "S9", rep(2021:2022, c(8, 45)))
  clone <- new_works(6, 5, "S10")
  clone$source_name <- "Journal S1"
  mutual <- new_works(7, 12, c("S1", "S4", "S5"))
  added <- rbind(overlap, same_refs, chatbot, open_data, growth, clone, mutual)
  works <- rbind(works, added)

  number <- match(works$source_id, paste0("S", 1:10))
  # The last one has a wrong check digit.
  issn <- c("99990016", "99990024", "99990032", "99990040", "99990059", "99990067", "99990075", "99990083",
            "99990091", "99990100")
  works$issn <- sub("^(.{4})", "\\1-", issn)[number]
  received <- as.Date(paste0(works$year, "-01-15")) + sample(0:150, nrow(works), TRUE)
  days <- sample(40:200, nrow(works), TRUE)
  fast <- works$source_id == "S2" & stats::runif(nrow(works)) < 0.6
  days[fast] <- sample(9:20, sum(fast), TRUE)
  days[1:2] <- 3L
  works$received <- received
  works$accepted <- received + days
  works$full_text <- paste("Funding: Agency F. Competing interests: none. Data availability: repository D.",
                           "Author contributions: all.")
  silent <- 11:15
  works$full_text[silent] <- "Author contributions: all."

  people <- do.call(rbind, lapply(added$work_id, function(w) {
    data.frame(work_id = w, author_id = sample(authors, 3), position = c("first", "middle", "last"),
               stringsAsFactors = FALSE)
  }))
  # Different authors for the works that share references and address.
  people$author_id[people$work_id %in% same_refs$work_id] <- sample(authors, 12)
  people$author_id[people$work_id %in% mutual$work_id & people$position == "first"] <- rep(c("A901", "A902"), each = 6)
  own <- people$work_id %in% growth$work_id[c(1, 9:24)] & people$position == "middle"
  people$author_id[own] <- "A950"
  people$author_name <- paste("Author", people$author_id)
  people$institution_id <- paste0("I", sample(1:40, nrow(people), TRUE))
  people$ror <- NA_character_
  people$country_code <- "ES"
  many <- authorships[rep(which(authorships$work_id == "W0010")[1], 5), ]
  many$institution_id <- paste0("I", 41:45)
  authorships <- rbind(authorships, people[, names(authorships)], many)
  rownames(authorships) <- NULL
  authorships$email <- paste0(tolower(authorships$author_id), "@example.org")
  authorships$email[authorships$work_id %in% same_refs$work_id[1:3] & authorships$position == "last"] <- "papers@example.com"

  pool <- works$work_id[seq_len(n_ordinary)]
  cites <- lapply(added$work_id, function(w) sample(pool, 15))
  names(cites) <- added$work_id
  common <- sample(pool, 14)
  for (w in same_refs$work_id) cites[[w]] <- c(common, sample(setdiff(pool, common), 1))
  for (i in 1:12) {
    other <- if (i <= 6) mutual$work_id[7:12] else mutual$work_id[1:6]
    cites[[mutual$work_id[i]]] <- c(other, sample(pool, 9))
  }
  references <- rbind(references, data.frame(work_id = rep(added$work_id, each = 15),
                                             cited_id = unlist(cites, use.names = FALSE), stringsAsFactors = FALSE))

  known <- function(signal, unit_type, unit_id) data.frame(signal, unit_type, unit_id, stringsAsFactors = FALSE)
  truth <- rbind(
    known("text_overlap", "work", overlap$work_id), known("shared_references", "work", same_refs$work_id),
    known("ai_text", "work", chatbot$work_id), known("open_data", "work", open_data$work_id),
    known("source_growth", "source_year", "S9@2022"), known("endogeny", "source", "S9"), known("journal_identity", "source", c("S1", "S10")),
    known("review_times", "source", "S2"), known("review_times", "work", works$work_id[1:2]),
    known("affiliations", "work", "W0010"), known("contacts", "work", same_refs$work_id[1:3]),
    known("trust_markers", "work", works$work_id[silent]), known("author_citations", "author_pair", "A901<->A902")
  )
  list(works = works, authorships = authorships, references = references, truth = truth)
}

#' Validate signals against known outcomes
#'
#' Compares the flagged rows of a signal table with a list of known positives
#' (for example `attr(fs_simulate(), "truth")` or a curated benchmark of
#' documented cases) and reports, for each signal, true positives, false
#' positives, false negatives, precision and recall.
#'
#' @param signals An `fs_signals` data frame.
#' @param truth A data frame with columns `signal`, `unit_type` and `unit_id`.
#' @return A data frame with one row per signal in `truth`. Signals that were
#'   not computed have missing values, not a recall of zero.
#' @export
#' @examples
#' x <- fs_simulate(seed = 1)
#' s <- fs_signals(x)
#' fs_validate(s, attr(x, "truth"))
fs_validate <- function(signals, truth) {
  check_args()
  need_table(signals, c("signal", "unit_type", "unit_id", "flagged"), "signals")
  if (!all(c("signal", "unit_type", "unit_id") %in% names(truth))) {
    stop("`truth` needs columns `signal`, `unit_type` and `unit_id`.", call. = FALSE)
  }
  key <- function(d) paste(d$signal, d$unit_type, d$unit_id)
  flagged <- signals[signals$flagged %in% TRUE, , drop = FALSE]
  computed <- attr(signals, "computed")
  if (!is.null(computed)) computed <- union(computed, unique(signals$signal))
  out <- lapply(unique(truth$signal), function(s) {
    if (!is.null(computed) && !s %in% computed) {
      return(data.frame(signal = s, true_positives = NA_integer_, false_positives = NA_integer_,
                        false_negatives = NA_integer_, precision = NA_real_, recall = NA_real_,
                        stringsAsFactors = FALSE))
    }
    t <- key(truth[truth$signal == s, ])
    f <- key(flagged[flagged$signal == s & flagged$unit_type %in% truth$unit_type[truth$signal == s], ])
    tp <- length(intersect(t, f))
    fp <- length(setdiff(f, t))
    fn <- length(setdiff(t, f))
    data.frame(signal = s, true_positives = tp, false_positives = fp, false_negatives = fn,
               precision = if (tp + fp) tp / (tp + fp) else NA_real_,
               recall = if (tp + fn) tp / (tp + fn) else NA_real_, stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}
