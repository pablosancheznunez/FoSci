# Faults that appeared with real data or absurd arguments.
test_that("the questions of a review form do not make reports look alike", {
  topic <- c("soil bacteria", "road safety", "heart surgery", "fish migration", "school meals", "sleep loss",
             "coral reefs", "knee pain", "crop yield", "urban noise", "bird song", "dental care")
  form <- paste("Is the work clearly and accurately presented and does it cite the current literature? Yes",
                "Is the study design appropriate and is the work technically sound? Partly",
                "Are sufficient details of methods and analysis provided to allow replication by others? No",
                "I confirm that I have read this submission and believe that I have an appropriate level of expertise.")
  r <- data.frame(review_id = 1:12, work_id = letters[1:12], text = paste("The sampling of", topic, "needs more detail", form))
  expect_false(any(fs_signal_reviews(r)$flagged))
  mill <- paste("The novelty of the work must be clearly highlighted at the end of the introduction and the conclusions",
                "should be supported by quantitative results while the language needs careful polishing by an expert.")
  r$text[2:4] <- paste(mill, form)
  expect_equal(which(fs_signal_reviews(r)$flagged[order(as.integer(fs_signal_reviews(r)$unit_id))]), 2:4)
  few <- r[2:3, ]
  expect_true(all(fs_signal_reviews(few)$flagged))
  expect_false(any(fs_signal_reviews(few, form = c(mill, form))$flagged))
})

test_that("pieces of grant numbers and names of programmes are not judged", {
  x <- fs_simulate(seed = 1)
  w <- x$works$work_id[1:24]
  a <- data.frame(work_id = w, funder = "F", award_id = c(rep("H2020", 6), rep("CAREER", 6), rep("2019/", 4), "2019/10234-1", "2019/99887-2",
                                                          rep("AB-774411", 6)))
  x$authorships <- data.frame(work_id = w, author_id = paste0("P", 1:24), author_name = NA, position = NA, institution_id = NA,
                              ror = NA, country_code = NA)
  s <- fs_signal_awards(x, a, min_works = 4)
  flagged <- stats::setNames(s$flagged, s$unit_id)
  expect_true(flagged[["F AB-774411"]])
  expect_true(is.na(flagged[["F CAREER"]]))
  expect_true(is.na(flagged[["F 2019/"]]))
})

test_that("impossible standard deviations and percentages are found, and possible ones are not", {
  expect_true(fs_check_sds("3.44", "2.47", 18)$flagged)
  expect_match(fs_check_sds("5.19", "1.40", 28)$detail, "this mean$")
  expect_true(is.na(fs_check_sds("5.1", "1.4", 500)$flagged))
  set.seed(1)
  wrong <- replicate(300, {
    n <- sample(5:40, 1)
    items <- sample(1:3, 1)
    v <- rowSums(matrix(sample(1:7, n * items, TRUE), n)) / items
    fs_check_sds(sprintf("%.2f", mean(v)), sprintf("%.2f", stats::sd(v)), n, items)$flagged
  })
  expect_false(any(wrong, na.rm = TRUE))
  p <- fs_check_percentages(c("37.5", "35", "120", "33.3", NA), n = c(20, 20, 20, 3, 5))
  expect_equal(p$flagged, c(TRUE, FALSE, TRUE, FALSE))
  expect_true(is.na(fs_check_percentages("35", 5000)$flagged))
})

test_that("one article is examined in one call", {
  s <- fs_check_article(c("Certainly! Here is a possible introduction for your topic.", NA, "t(28) = 2.20, p = .001.",
                          "ORCID: 0000-0002-1825-0098. ISSN (online): 0378-5955. ISBN 978-3-16-148410-0. NCT0428."))
  flagged <- s$unit_label[s$signal == "identifiers" & s$flagged]
  expect_setequal(flagged, c("0000-0002-1825-0098", "NCT0428"))
  expect_true(all(c("ai_text", "pvalues", "trust_markers") %in% s$signal[s$flagged %in% TRUE]))
  expect_error(fs_check_article(NA_character_), "`text`")
})

test_that("results do not depend on the order of the data or the language of the computer", {
  x <- fs_simulate(seed = 2)
  a <- fs_signals(x)
  y <- fs_corpus(x$works[rev(seq_len(nrow(x$works))), ], x$authorships[rev(seq_len(nrow(x$authorships))), ],
                 x$references[rev(seq_len(nrow(x$references))), ])
  expect_equal(as.data.frame(fs_signals(y)), as.data.frame(a), ignore_attr = TRUE)
  old <- Sys.getlocale("LC_COLLATE")
  on.exit(Sys.setlocale("LC_COLLATE", old))
  Sys.setlocale("LC_COLLATE", "C")
  expect_equal(as.data.frame(fs_signals(x)), as.data.frame(a), ignore_attr = TRUE)
})

test_that("absurd arguments get an explanation, never an internal error", {
  x <- fs_simulate(seed = 1)
  ids <- x$works$work_id[c(1:30, 401:430)]
  x <- fs_corpus(x$works[x$works$work_id %in% ids, ], x$authorships[x$authorships$work_id %in% ids, ],
                 x$references[x$references$work_id %in% ids, ])
  calls <- list(
    fs_signal_retractions = list(corpus = x), fs_signal_citation_stacking = list(corpus = x),
    fs_signal_title_templates = list(corpus = x), fs_signal_text_overlap = list(corpus = x), fs_signal_endogeny = list(corpus = x),
    fs_signal_institutions = list(corpus = x), fs_signal_excess_words = list(corpus = x), fs_network = list(corpus = x),
    fs_check_sds = list(mean = "3.44", sd = "2.47", n = 18), fs_check_percentages = list(percentage = "35", n = 20),
    fs_check_baseline = list(m1 = 1:6, sd1 = 1, n1 = 10, m2 = 1:6, sd2 = 1, n2 = 10), fs_check_means = list(mean = "1.25", n = 4),
    fs_check_digits = list(x = 1:200), fs_check_wording = list(text = "a", evidence_level = "signal"), fs_check_article = list(text = "a b"))
  absurd <- list(NULL, NA, character(), "a", -1, Inf, NaN, TRUE, list(), data.frame(), c(1, 2), factor("a"), mean)
  internal <- character()
  for (f in names(calls)) for (arg in setdiff(names(formals(f)), "...")) for (value in absurd) {
    args <- calls[[f]]
    args[arg] <- list(value)
    e <- tryCatch({ do.call(f, args); NULL }, error = identity, warning = identity)
    if (!is.null(e) && !is.null(conditionCall(e))) internal <- c(internal, paste(f, arg, conditionMessage(e)))
  }
  expect_equal(internal, character())
})

test_that("a service that fails does not accuse anyone", {
  refs <- data.frame(doi = c("10.1000/a", NA), title = c("A title", "Another title"))
  for (broken in list(function(url) list(), function(url) stop("HTTP 500 from x", call. = FALSE))) {
    local_mocked_bindings(get_json = broken)
    expect_true(is.na(fs_check_references(refs[2, ])$flagged))
    expect_false(any(fs_check_references(refs)$flagged %in% TRUE))
  }
  local_mocked_bindings(get_json = function(url) list(message = list(items = list())))
  expect_true(fs_check_references(refs[2, ])$flagged)
})

test_that("answers that are not JSON are explained", {
  local_mocked_bindings(get_text = function(url) "<html>error</html>")
  expect_error(fs_collect_trials("NCT00000001"), "Unexpected answer")
  expect_error(fs_collect_openalex("x:1"), "Unexpected answer")
})

test_that("texts are kept when Europe PMC fails", {
  x <- fs_simulate(seed = 1)
  w <- x$works[1:2, ]
  w$pmcid <- c("PMC1", "PMC2")
  w$full_text <- c("one", NA)
  local_mocked_bindings(get_text = function(url) stop("HTTP 500 from x", call. = FALSE))
  expect_warning(y <- fs_add_full_text(fs_corpus(w)), "2 text")
  expect_equal(y$works$full_text, c("one", NA))
})
