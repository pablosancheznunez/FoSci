x <- fs_simulate(seed = 1)

test_that("trials are compared with their registration", {
  t <- data.frame(trial_id = c("A", "B", "C", "D"), registered = c("2020-01-10", "2021-06-01", "2020-03-20", "2020-01-01"),
                  start = c("2020-02-01", "2020-03-01", "2020-03", "2020-02-01"), completion = c("2021-01-01", "2030-05-01", NA, "2021-01-01"),
                  results = c("2021-09-01", NA, NA, NA), outcomes = c("Mortality at 28 days", "Pain", "", NA),
                  status = c("COMPLETED", "RECRUITING", "COMPLETED", "WITHDRAWN"))
  r <- data.frame(trial_id = c("A", "A", "C"), outcome = c("Length of stay", "28-day mortality", "Pain"))
  s <- fs_signal_trials(t, r, today = as.Date("2026-01-01"))
  expect_equal(s$flagged, c(TRUE, TRUE, FALSE, FALSE))
  expect_match(s$detail[1], "^1 reported primary")
  expect_match(s$detail[2], "registered 457 days")
  expect_error(fs_signal_trials(rbind(t, t)), "unique")
  expect_equal(late_date(c("2020-02", "2021-02", "x")), as.Date(c("2020-02-29", "2021-02-28", NA)))
  expect_error(fs_collect_trials("abc"), "not valid")
})

test_that("registrations are parsed", {
  local_mocked_bindings(get_json = function(url) list(studies = list(list(protocolSection = list(
    identificationModule = list(nctId = "NCT00000001", briefTitle = "T"),
    statusModule = list(overallStatus = "COMPLETED", studyFirstSubmitDate = "2020-01-02", startDateStruct = list(date = "2020-03")),
    outcomesModule = list(primaryOutcomes = list(list(measure = "a"), list(measure = "b"))))))))
  expect_warning(t <- fs_collect_trials(c("NCT00000001", "NCT00000002")), "Not found: NCT00000002")
  expect_equal(t$outcomes, "a | b")
  expect_equal(t$start, as.Date("2020-03-31"))
  expect_true(is.na(t$results))
})

test_that("grants shared by unrelated groups are flagged, and those of one group are not", {
  w <- x$works[1:12, ]
  a <- data.frame(work_id = w$work_id, author_id = c(paste0("P", 1:6), rep("Q", 6)), author_name = NA, position = NA,
                  institution_id = NA, ror = NA, country_code = NA)
  s <- fs_signal_awards(fs_corpus(w, a), data.frame(work_id = w$work_id, award_id = rep(c("g10001", "g10002"), each = 6),
                                                    start = c(2030, rep(2000, 11))))
  expect_equal(s$flagged[s$unit_type == "award"], c(TRUE, FALSE))
  expect_equal(s$unit_id[s$unit_type == "work"], w$work_id[1])
})

test_that("institutions are compared in three measures", {
  y <- x
  y$works$is_retracted <- FALSE
  i <- which(!duplicated(y$authorships$work_id))[1:40]
  y$authorships$institution_id[i] <- "BAD"
  y$works$is_retracted[y$works$work_id %in% y$authorships$work_id[i][1:20]] <- TRUE
  s <- fs_signal_institutions(y)
  expect_true(s$flagged[s$unit_id == "BAD | retractions"])
  expect_setequal(unique(sub("^.* \\| ", "", s$unit_id)), c("retractions", "joint affiliations", "growth"))
})

test_that("boards are compared and members counted, without names", {
  y <- x
  s1 <- y$works$work_id[y$works$source_id == "S1"]
  y$authorships$author_id[y$authorships$work_id %in% s1[1:25] & y$authorships$position == "first"] <- "ED"
  b <- data.frame(source_id = c(rep("S1", 4), rep("S2", 4)), author_id = c("ED", "Z1", "Z2", "Z3", "Z1", "Z2", "Z3", "Z4"))
  s <- fs_signal_boards(y, b)
  expect_true(s$flagged[s$unit_id == "S1"])
  expect_match(s$detail[s$unit_id == "S1<->S2"], "share 3 members")
  # Above the other journals, but not above a quarter of the works.
  n <- s$n[s$unit_id == "S1"]
  few <- x
  few$authorships$author_id[few$authorships$work_id %in% s1[seq_len(floor(n / 5))] & few$authorships$position == "first"] <- "ED"
  expect_false(any(fs_signal_boards(few, b[b$author_id != "Z1", ])$flagged))
  expect_false(any(grepl("ED", unlist(s[c("unit_id", "unit_label", "detail")]))))
})

test_that("rings are found where no pair is reciprocal", {
  src <- rep(LETTERS[1:8], each = 20)
  w <- x$works[1:160, ]
  w$work_id <- sprintf("R%03d", 1:160)
  w$source_id <- src
  set.seed(1)
  to <- c(A = "B", B = "C", C = "A")
  refs <- do.call(rbind, lapply(1:160, function(i) {
    pool <- if (src[i] %in% names(to)) c(sample(which(src == to[src[i]]), 6), sample(160, 4)) else sample(160, 10)
    data.frame(work_id = w$work_id[i], cited_id = w$work_id[pool])
  }))
  s <- fs_signal_citation_rings(fs_corpus(w, references = refs))
  expect_equal(s$unit_id, "A + B + C")
  expect_equal(nrow(fs_signal_citation_rings(x)), 0)
})

test_that("words that spread are found", {
  y <- x
  late <- y$works$year == 2023
  y$works$abstract[late] <- paste(y$works$abstract[late], "delving")
  s <- fs_signal_excess_words(y)
  expect_equal(s$unit_id[s$flagged], "delving@2023")
})

test_that("reviews and attention need the traits described", {
  same <- paste(rep("the authors should discuss recent literature on this important topic", 3), collapse = " and ")
  r <- data.frame(review_id = 1:4, work_id = c("a", "b", "c", "c"), text = c(same, same, "short", NA),
                  invited = "2024-01-01", returned = c("2024-01-20", "2024-01-20", "2024-01-01", "2024-02-01"),
                  requested = c(0, 0, 0, 4), own = c(0, 0, 0, 3))
  s <- fs_signal_reviews(r)
  expect_true(all(s$flagged))
  expect_match(s$detail[4], "3 of 4")
  r$work_id <- "a"
  expect_false(fs_signal_reviews(r)$flagged[1])
  m <- data.frame(work_id = rep(c("bot", "ok"), each = 40), account = c(rep(1:2, 20), 1:40),
                  date = c(rep("2024-01-01", 40), as.character(as.Date("2024-01-01") + 1:40)))
  expect_equal(fs_signal_attention(m)$flagged, c(TRUE, FALSE))
})

test_that("identifiers are checked by their digits", {
  good <- c("0000-0002-1825-0097", "0000-0002-1694-233X", "https://ror.org/03ths8210", "0378-5955", "978-3-16-148410-0",
            "0-306-40615-2", "https://doi.org/10.1000/182", "NCT04280705")
  expect_false(any(fs_check_identifiers(good)$flagged))
  bad <- c("0000-0002-1825-0098", "03ths8211", "0378-5954", "978-3-16-148410-1", "0-306-40615-3")
  expect_true(all(fs_check_identifiers(bad)$flagged))
  expect_true(is.na(fs_check_identifiers("foo")$flagged))
})

test_that("links are extracted without punctuation and judged by status", {
  expect_equal(fs_extract_links("At https://en.wikipedia.org/wiki/R_(language)). (https://a.b/c). https://a.b/c, <https://z.w/q>"),
               c("https://en.wikipedia.org/wiki/R_(language)", "https://a.b/c", "https://z.w/q"))
  local_mocked_bindings(visit = function(url) switch(sub("^.*/", "", url), ok = 200L, gone = 404L, wall = 403L, NA_integer_))
  s <- fs_check_links(paste0("https://a.b/", c("ok", "gone", "wall", "dead")))
  expect_equal(stats::setNames(s$flagged, basename(s$unit_id)), c(dead = TRUE, gone = TRUE, ok = FALSE, wall = NA))
})

test_that("baseline tables too alike or too different are flagged", {
  m <- c(54, 27, 132, 81, 5.6, 98)
  sd <- c(9, 4, 15, 9, 1.2, 14)
  expect_match(fs_check_baseline(m, sd, 50, m, sd, 50)$detail, "too alike")
  far <- fs_check_baseline(m, sd, 50, m + 5 * sd, sd, 50)
  expect_true(far$flagged)
  expect_match(far$detail, "too different")
  # As if the standard errors of an ordinary table had been given.
  errors <- fs_check_baseline(m, sd, 50, m + sd, sd, 50)
  expect_true(is.na(errors$flagged))
  expect_match(errors$detail, "standard errors")
  expect_true(is.na(fs_check_baseline(m, 0, 50, m + 1, 0, 50)$flagged))
  expect_true(is.na(fs_check_baseline(1, 1, 10, 1, 1, 10)$flagged))
  # Honest tables, with rounding, are seldom flagged.
  set.seed(1)
  flagged <- replicate(300, {
    g <- lapply(1:2, function(i) matrix(stats::rnorm(320), 8))
    r <- function(k, f) round(apply(g[[k]], 1, f), 2)
    fs_check_baseline(r(1, mean), r(1, stats::sd), 40, r(2, mean), r(2, stats::sd), 40)$flagged
  })
  expect_lt(mean(flagged), 0.02)
})
