x <- fs_simulate(seed = 1)
rw <- function() {
  path <- system.file("extdata", "retraction_watch_example.csv", package = "FoSci")
  fs_link_retractions(x, fs_read_retraction_watch(path))
}

test_that("texts are compared by word sequences", {
  t <- c(a = "one two three four five six seven", b = "zero two three four five six seven", c = "other")
  p <- fs_compare_texts(t, words = 3, min_words = 5)
  expect_equal(c(p$a, p$b), c("a", "b"))
  expect_equal(p$similarity, 4 / 6)
  expect_equal(nrow(fs_compare_texts(c(NA, NA))), 0)
})

test_that("shared references need different authors unless asked otherwise", {
  y <- x
  y$authorships$author_id[y$authorships$work_id %in% paste0("W920", 1:4)] <- "A001"
  expect_equal(nrow(fs_signal_shared_references(y)), 0)
  expect_equal(nrow(fs_signal_shared_references(y, different_authors = FALSE)), 4)
})

test_that("trust markers are found in English and Spanish", {
  m <- fs_trust_markers(c("This work was supported by X. The authors declare no conflict of interest.",
                          "Financiaci\u00f3n: Y. Disponibilidad de datos: Z. Consentimiento informado.", NA))
  expect_equal(m$funding, c(TRUE, TRUE, NA))
  expect_equal(m$conflicts, c(TRUE, FALSE, NA))
  expect_equal(m$data, c(FALSE, TRUE, NA))
  expect_equal(m$ethics, c(FALSE, TRUE, NA))
})

test_that("journal identity checks ISSN digits and lists", {
  expect_equal(valid_issn(c("03785955", "03785954", "2434561X", NA)), c(TRUE, FALSE, TRUE, FALSE))
  s <- fs_signal_journal_identity(x, hijacked = data.frame(issn = "9999-0024"))
  expect_match(s$detail[s$unit_id == "S2"], "list of hijacked")
  expect_error(fs_signal_journal_identity(x, data.frame(a = 1)), "name")
})

test_that("acceptance before reception is reported", {
  y <- x
  y$works$accepted[5] <- y$works$received[5] - 2
  s <- fs_signal_review_times(y)
  expect_match(s$detail[s$unit_id == y$works$work_id[5]], "before")
})

test_that("growth is not judged in a sample", {
  y <- x
  y$provenance$sampled <- TRUE
  expect_true(all(is.na(fs_signal_source_growth(y)$flagged)))
})

test_that("contact addresses are masked", {
  s <- fs_signal_contacts(x)
  expect_match(s$detail[1], "p***@example.com", fixed = TRUE)
  expect_false(any(grepl("papers@", s$detail)))
})

test_that("only references later than the retraction are flagged", {
  y <- x
  y$references <- rbind(y$references, data.frame(work_id = "W0001", cited_id = "W9001"))
  y$works$year[1] <- 2025L
  s <- fs_signal_retracted_references(y, rw())
  expect_equal(s$unit_id[s$flagged], "W0001")
})

test_that("sneaked references and silent changes are counted", {
  printed <- x$references[x$references$work_id == "W0001", ][-(1:4), ]
  s <- fs_signal_sneaked_references(x, printed)
  expect_equal(s$statistic, 4)
  expect_true(s$flagged)
  new <- x
  new$works$title[1:2] <- c("Another", paste("[Retracted]", x$works$title[2]))
  s <- fs_signal_silent_changes(x, new)
  expect_equal(s$unit_id, "W0001")
  expect_false(fs_signal_silent_changes(x, new, corrected = "W0001")$flagged)
  expect_equal(nrow(fs_signal_silent_changes(x, x)), 0)
})

test_that("person-level analyses need an explicit opt-in", {
  expect_error(fs_signal_author_citations(x), "include_individuals")
  expect_error(fs_network(x, "coauthors"), "include_individuals")
})

test_that("only independent kinds of signal make a pattern", {
  s <- signal_frame("title_templates", "1", "work", "W1", "t", flagged = TRUE, alternatives = "a")
  same <- signal_frame("text_overlap", "1", "work", "W1", "t", flagged = TRUE, alternatives = "b")
  other <- signal_frame("contacts", "1", "work", "W1", "t", flagged = TRUE, alternatives = "c")
  expect_equal(fs_converge(bind_signals(s, same))$evidence_level, "signal")
  p <- fs_converge(bind_signals(s, same, other))
  expect_equal(p$evidence_level, "pattern")
  expect_equal(p$alternatives, "a | b | c")
})

test_that("networks number their components", {
  w <- x$works[1:4, ]
  a <- data.frame(work_id = w$work_id[c(1, 1, 2, 2, 3)], author_id = letters[1:5], author_name = letters[1:5],
                  position = NA, institution_id = paste0("I", c(1, 2, 2, 3, 4)), ror = NA, country_code = NA)
  net <- fs_network(fs_corpus(w, a), "institutions")
  expect_equal(net$edges$weight, c(1, 1))
  expect_equal(net$nodes$component, c(1, 1, 1, 2))
})

test_that("mentions carry what is known about the work", {
  m <- data.frame(doi = c("https://doi.org/10.9999/SIM.T1", "10.9999/sim.7", "x"), date = c("2024-06-01", "2023-01-01", NA))
  out <- fs_trace_mentions(x, m, fs_signals(x), rw())
  expect_equal(out$work_id, c("W9001", "W0007", NA))
  expect_equal(out$after_notice, c(TRUE, NA, NA))
  expect_equal(out$evidence_level, c("established", NA, NA))
})

test_that("every function in the table of threats exists", {
  f <- setdiff(unlist(strsplit(fs_threats()$functions, ", ")), "none")
  expect_true(all(f %in% getNamespaceExports("FoSci")))
})

test_that("cases accept computed claims that quote loaded words", {
  y <- fs_corpus(transform(x$works[1, ], title = "A fake neural organization"))
  case <- fs_case_add_signals(fs_case("a", "b?"), fs_signal_tortured_phrases(y))
  expect_match(case$items$claim, "fake neural organization")
})

test_that("the paper mill screen joins several notices", {
  two <- rw()[c(1, 1), ]
  two$nature <- c("Expression of concern", "Retraction")
  two$reasons <- c("Investigation", "Paper Mill")
  pm <- fs_pm_screen(x, two)
  expect_equal(pm$notice[pm$work_id == "W9001"], "Retraction")
  expect_match(pm$notice_reasons[pm$work_id == "W9001"], "Investigation")
})

test_that("PubMed dates and article texts are parsed", {
  xml <- paste0("<PubmedArticle><PMID Version=\"1\">12</PMID><PubMedPubDate PubStatus=\"received\"><Year>2020</Year>",
                "<Month>1</Month><Day>5</Day></PubMedPubDate></PubmedArticle><PubmedArticle><PMID>13</PMID></PubmedArticle>")
  d <- parse_pubmed_dates(xml)
  expect_equal(d$pmid, c("12", "13"))
  expect_equal(d$received, as.Date(c("2020-01-05", NA)))
  expect_true(all(is.na(d$accepted)))
  expect_equal(xml_text("<p>A <italic>b</italic>c &lt;1</p><ref-list><ref>z</ref></ref-list>"), "A bc <1")
})
