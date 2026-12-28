test_that("GRIM keeps final zeros and knows when it cannot test", {
  s <- fs_check_means(c("5.19", "5.18", "2.5"), n = c(28, 28, 200))
  expect_equal(s$flagged, c(TRUE, FALSE, NA))
  expect_error(fs_check_means(5.1, 28), "as text")
  expect_error(fs_check_means("5.19", 2.5), "whole")
  # Every mean that whole numbers can give is accepted.
  for (n in c(7, 28, 60)) {
    m <- sprintf("%.2f", (0:(3 * n)) / n)
    expect_false(any(fs_check_means(m, rep(n, length(m)))$flagged))
  }
})

test_that("p-values are recomputed with rounding, tails and inequalities", {
  s <- fs_check_pvalues(paste("t(28) = 2.20, p = .036; F(1, 28) = 1.30, p = .01; z = 1.70, p = .045;",
                              "r(48) = .30, p < .05; chi2(1, N = 90) = 3.84, p = .05; t = 2.1, p = .04"))
  expect_equal(s$flagged, c(FALSE, TRUE, FALSE, FALSE, FALSE, NA))
  expect_match(s$detail[3], "one-tailed")
  expect_equal(nrow(fs_check_pvalues("nothing here")), 0)
})

test_that("digits are tested only with enough numbers", {
  expect_true(fs_check_digits(rep(c(5, 10), 200))$flagged)
  expect_false(fs_check_digits(0:999)$flagged)
  expect_true(is.na(fs_check_digits(1:10)$flagged))
  expect_false(fs_check_digits(2^(1:500), "first", id = "powers")$flagged)
})

test_that("repeated rows and derived columns are found", {
  d <- data.frame(a = c(1.21, 3.52, 1.21, 4.03), b = c(7.7, 5.1, 7.7, 2.9), c = c(9.31, 2.2, 9.31, 8))
  d$e <- d$a + 2
  d$f <- d$b * 3
  s <- fs_check_duplicates(d)
  expect_equal(s$unit_id, c("row 00001", "row 00003", "a ~ e", "b ~ f"))
  expect_equal(nrow(fs_check_duplicates(data.frame(a = 1:3, b = "x"))), 0)
})

blot <- function(seed) {
  set.seed(seed)
  matrix(stats::runif(120), 12)[rep(1:12, each = 8), rep(1:10, each = 8)]
}

test_that("images match when turned, mirrored or resized", {
  a <- blot(1)
  s <- fs_check_images(list(a = a, mirrored = a[, 80:1], turned = t(a[96:1, ]), small = a[seq(1, 96, 2), seq(1, 80, 2)],
                            other = blot(2), flat = matrix(0.5, 40, 40)))
  expect_equal(nrow(s), 6)
  expect_false(any(grepl("other|flat", s$unit_id)))
  expect_equal(attr(s, "not_screened"), 1)
  expect_equal(nrow(fs_check_images(list(a))), 0)
  expect_error(fs_check_images("x.tif"), "PNG and JPEG")
})

test_that("copied regions are located within and between images", {
  set.seed(1)
  m <- matrix(stats::runif(150 * 150), 150)
  expect_equal(nrow(fs_check_regions(list(m))), 0)
  m[81:120, 91:130] <- m[11:50, 21:60]
  other <- matrix(stats::runif(80 * 80), 80)
  other[1:40, 1:40] <- m[101:140, 1:40]
  s <- fs_check_regions(list(m = m, o = other))
  expect_equal(s$unit_id, c("m [101,1] ~ o [1,1]", "m [11,21] ~ m [81,91]"))
  expect_equal(s$observed, c(625, 625))
})

test_that("PNG files are read", {
  skip_if_not_installed("png")
  dir <- tempfile()
  dir.create(dir)
  files <- file.path(dir, c("a.png", "b.png"))
  png::writePNG(blot(1), files[1])
  png::writePNG(blot(1)[96:1, ], files[2])
  expect_equal(fs_check_images(files)$unit_id, "a.png ~ b.png")
})

test_that("references are judged by DOI and title", {
  local_mocked_bindings(get_json = function(url) {
    if (grepl("handles/10.1%2Fbad", url, fixed = TRUE)) stop("HTTP 404 from x")
    if (grepl("handles", url)) return(list(responseCode = 1))
    if (grepl("rows=5", url)) return(list(message = list(items = list(list(DOI = "10.1/z", title = list("Forest soils"))))))
    list(message = list(title = list("The GRIM Test"), subtitle = list("A Simple Technique")))
  })
  s <- fs_check_references(data.frame(
    doi = c("10.1/a", "10.1/bad", "10.1/a", NA, NA, NA),
    title = c("The GRIM test: a simple technique", "x", "Wheat", "Forest soils", "Invented bibliography", NA)))
  expect_equal(s$flagged, c(FALSE, TRUE, TRUE, FALSE, TRUE, NA))
  expect_equal(nrow(fs_check_references(data.frame(title = character()))), 0)
})
