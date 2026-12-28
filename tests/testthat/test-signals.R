x <- fs_simulate(seed = 1)

test_that("every signal recovers the planted cases without false positives", {
  s <- rbind(fs_signals(x), fs_signal_productivity(x, include_individuals = TRUE),
             fs_signal_author_citations(x, include_individuals = TRUE))
  v <- fs_validate(s, attr(x, "truth"))
  expect_equal(v$recall, rep(1, nrow(v)))
  expect_equal(v$precision, rep(1, nrow(v)))
})

test_that("signal tables share columns, level and ordering rules", {
  s <- fs_signals(x)
  expect_s3_class(s, "fs_signals")
  expect_named(s, c("signal", "method_version", "unit_type", "unit_id", "unit_label", "observed",
                    "expected", "statistic", "n", "flagged", "evidence_level", "detail", "alternatives"))
  expect_true(all(s$evidence_level == "signal"))
  expect_true(all(nzchar(s$alternatives)))
  for (sig in unique(s$signal)) {
    ids <- s$unit_id[s$signal == sig & s$unit_type == s$unit_type[s$signal == sig][1]]
    expect_identical(ids, sort(ids))
  }
  expect_output(print(s), "not evidence of misconduct")
})

test_that("reciprocal citation stacking is labelled", {
  s <- fs_signal_citation_stacking(x)
  expect_equal(s$detail[s$unit_id %in% c("S7->S8", "S8->S7")], c("reciprocal", "reciprocal"))
})

test_that("person-level signals need an explicit opt-in", {
  expect_error(fs_signal_productivity(x), "include_individuals")
})

test_that("retraction rates use Wilson intervals and minimum sizes", {
  s <- fs_signal_retractions(x, min_works = 1e6)
  expect_false(any(s$flagged))
  expect_equal(fs_signal_retractions(x, by = "publisher")$unit_type[1], "publisher")
})

test_that("tortured phrases report what was found and what cannot be screened", {
  w <- x$works
  w$title[1] <- NA
  w$abstract[1] <- NA
  w$full_text[1] <- NA
  y <- fs_corpus(w, x$authorships, x$references)
  s <- fs_signal_tortured_phrases(y)
  expect_equal(attr(s, "not_screened"), 1)
  expect_match(s$detail[1], "for \"")
  own <- data.frame(tortured = "research on the application", expected = "-")
  expect_equal(nrow(fs_signal_tortured_phrases(x, own)), 12)
  expect_error(fs_signal_tortured_phrases(x, data.frame(a = 1)), "tortured")
})

test_that("signals handle tiny corpora", {
  tiny <- fs_corpus(x$works[1, ])
  expect_equal(nrow(fs_signal_title_templates(tiny)), 0)
  expect_equal(nrow(fs_signal_citation_stacking(tiny)), 0)
  expect_error(fs_signals("x"), "fs_corpus")
})

test_that("a corpus without retractions flags no journal", {
  w <- x$works
  w$is_retracted <- FALSE
  expect_false(any(fs_signal_retractions(fs_corpus(w))$flagged))
})

test_that("retraction notices are not counted as works", {
  w <- x$works
  w$type[w$source_id == "S3"] <- "retraction"
  expect_false("S3" %in% fs_signal_retractions(fs_corpus(w))$unit_id)
  expect_false("S9@2022" %in% fs_signal_source_growth(fs_corpus(transform(w, type = "retraction")))$unit_id)
})

test_that("numeric identifiers link references to works", {
  w <- x$works[1:40, ]
  w$work_id <- 101:140
  w$source_id <- rep(c("A", "B"), each = 20)
  s <- fs_signal_citation_stacking(fs_corpus(w, references = data.frame(work_id = 101:110, cited_id = 121:130)))
  expect_true("A->B" %in% s$unit_id)
  expect_false(anyNA(s$flagged[s$unit_type == "source_pair"]))
  # Two journals are too few to judge self-citation.
  expect_true(all(is.na(s$flagged[s$unit_type == "source"])))
})

test_that("titles are compared in small corpora and in any script, but not when short", {
  w <- x$works[1:8, ]
  w$title[1:5] <- x$works$title[x$works$work_id %in% paste0("W900", 1:5)]
  expect_equal(nrow(fs_signal_title_templates(fs_corpus(w))), 5)
  w$title <- "Editorial"
  expect_equal(nrow(fs_signal_title_templates(fs_corpus(w))), 0)
  w$title <- "\u0418\u0441\u0441\u043b\u0435\u0434\u043e\u0432\u0430\u043d\u0438\u0435 \u043f\u0440\u0438\u043c\u0435\u043d\u0435\u043d\u0438\u044f \u043c\u0435\u0442\u043e\u0434\u0430"
  expect_equal(nrow(fs_signal_title_templates(fs_corpus(w))), 8)
})

test_that("phrases match across line breaks and hyphens, and regex characters are literal", {
  w <- x$works[1:3, ]
  w$title <- c("counterfeit\nconsciousness", "Counterfeit-Consciousness", "a [b (c")
  expect_equal(nrow(fs_signal_tortured_phrases(fs_corpus(w))), 2)
  own <- data.frame(tortured = c("[b (c", "", NA), expected = "z")
  expect_equal(nrow(fs_signal_tortured_phrases(fs_corpus(w), own)), 1)
})

test_that("unknown signals are refused and missing data are reported", {
  expect_error(fs_signals(x, "nope"), "Unknown signal")
  plain <- x
  plain$works$received <- NULL
  plain$authorships$email <- NULL
  s <- fs_signals(plain)
  expect_equal(attr(s, "skipped"), c("review_times", "contacts"))
  v <- fs_validate(s, attr(x, "truth"))
  expect_true(all(is.na(v$recall[v$signal %in% c("review_times", "contacts", "productivity")])))
  expect_error(fs_signal_review_times(plain), "lacks column")
})

test_that("empty corpora give empty tables that can be reported", {
  s <- fs_signals(fs_corpus(x$works[0, ]))
  expect_equal(nrow(s), 0)
  expect_equal(nrow(fs_converge(s)), 0)
  expect_true(file.exists(fs_report(s, tempfile(fileext = ".html"))))
})
