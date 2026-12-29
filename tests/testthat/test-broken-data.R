# Damaged corpora: every function has to answer with a table or a clear error.
base <- local({
  x <- fs_simulate(seed = 1)
  ids <- x$works$work_id[c(1:60, 401:480)]
  lapply(unclass(x)[1:3], function(d) d[d$work_id %in% ids, ])
})
damage <- list(
  empty = function(y) lapply(y, function(d) d[0, ]),
  one = function(y) { y$works <- y$works[1, ]; y },
  no_authors = function(y) { y$authorships <- NULL; y },
  all_missing = function(y) {
    y$works[setdiff(names(y$works), "work_id")] <- NA
    y$authorships[setdiff(names(y$authorships), "work_id")] <- NA
    y
  },
  factors = function(y) lapply(y, function(d) { d[] <- lapply(d, function(v) if (is.character(v)) factor(v) else v); d }),
  repeated = function(y) { y$authorships <- rbind(y$authorships, y$authorships); y$references <- rbind(y$references, y$references); y },
  orphans = function(y) { y$references$cited_id <- "Z"; y$authorships$work_id <- "Z"; y },
  strange_text = function(y) {
    y$works$title <- rep_len(c("", "<i></i>", "a|b (c [d \\ e $ ^ * + ? {1}", NA, strrep("x ", 2000)), nrow(y$works))
    y$works$abstract <- y$works$title
    y
  },
  latin1 = function(y) { y$works$title[1:4] <- "Investigaci\xf3n sobre educaci\xf3n superior"; y },
  bad_dates = function(y) { y$works$received <- "x"; y$works$year <- rep_len(c(-5, NA, 99999), nrow(y$works)); y },
  missing_ids = function(y) {
    y$authorships$author_id[1:30] <- NA
    y$references$work_id[1:10] <- NA
    y$works$source_id[1:20] <- ""
    y
  }
)

for (name in names(damage)) {
  test_that(paste("damaged corpus:", name), {
    x <- do.call(fs_corpus, damage[[name]](base))
    expect_no_warning(s <- fs_signals(x))
    expect_s3_class(s, "fs_signals")
    expect_false(anyNA(s$unit_id) || any(!nzchar(s$unit_id)))
    expect_no_error(fs_converge(s))
    expect_no_error(fs_pm_screen(x))
    expect_no_error(fs_signal_productivity(x, include_individuals = TRUE))
    expect_no_error(fs_signal_author_citations(x, include_individuals = TRUE))
    for (type in c("citations", "institutions")) expect_no_error(fs_network(x, type))
    expect_true(file.exists(fs_report(s, tempfile(fileext = ".html"), corpus = x)))
  })
}

test_that("wrong arguments are explained", {
  x <- do.call(fs_corpus, base)
  expect_error(fs_signal_retractions(x, conf = 2), "`conf`")
  expect_error(fs_signal_title_templates(x, threshold = "a"), "`threshold`")
  expect_error(fs_link_retractions(x, data.frame(a = 1)), "lacks column")
  expect_error(fs_normalise_openalex(list(error = "x")), "OpenAlex")
  expect_error(fs_simulate(NA), "`seed`")
  expect_error(fs_check_images("no.png"), "File not found")
  expect_error(fs_check_means(c("1.2", "1.3", "1.4"), c(4, 3)), "one per mean")
  expect_equal(nrow(fs_trace_mentions(x, data.frame(doi = character()))), 0)
})
