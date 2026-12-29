#' Checks of reported numbers
#'
#' Checks on the numbers of an article or on its data. They return the same
#' table as the other signals, so that the results can go into a case.
#'
#' * `fs_check_means()` is the GRIM test (Brown and Heathers, 2017): the mean
#'   of `n` whole numbers can only take some values, and a reported mean
#'   outside them cannot be right. Only for whole-number data such as Likert
#'   items and counts.
#' * `fs_check_sds()` is the GRIMMER test (Anaya, 2016), the same idea for
#'   standard deviations: the squares of whole numbers also add up to a whole
#'   number.
#' * `fs_check_percentages()` flags percentages that no count out of `n` gives.
#' * `fs_check_pvalues()` finds results in APA style in a text, such as
#'   `t(28) = 2.20, p = .036`, recomputes the p-value and flags those that do
#'   not match, allowing for rounding and for one-tailed tests.
#' * `fs_check_digits()` tests whether last digits are equally frequent, or
#'   whether first digits follow Benford's law.
#' * `fs_check_duplicates()` finds repeated rows in a dataset, and columns that
#'   are another column plus or times a constant.
#'
#' The packages scrutiny and statcheck go further into means and p-values.
#'
#' @param mean Reported means **as text**, because `"3.50"` and `"3.5"` do not
#'   say the same.
#' @param n Number of participants behind each result.
#' @param items Number of whole-number items averaged per participant.
#' @param ids Names of the results.
#' @return An `fs_signals` data frame.
#' @references Anaya, J. (2016). The GRIMMER test: a method for testing the
#'   validity of reported measures of variability. *PeerJ Preprints*, 4,
#'   e2400v1. \doi{10.7287/peerj.preprints.2400v1}
#'
#'   Brown, N. J. L. and Heathers, J. A. J. (2017). The GRIM test: a
#'   simple technique detects numerous anomalies in the reporting of results in
#'   psychology. *Social Psychological and Personality Science*, 8(4), 363-369.
#'   \doi{10.1177/1948550616673876}
#' @name fs_checks
#' @export
#' @examples
#' fs_check_means(c("5.19", "5.18"), n = 28)
fs_check_means <- function(mean, n, items = 1, ids = seq_along(mean)) {
  check_args()
  if (!is.character(mean)) stop("Give `mean` as text, for example \"3.50\", to keep its final zeros.", call. = FALSE)
  if (!length(n) %in% c(1L, length(mean))) stop("Give one `n`, or one per mean.", call. = FALSE)
  if (!is.numeric(items) || anyNA(items) || any(items < 1 | items > 1e6) || any(items != round(items))) {
    stop("`items` must be a positive whole number.", call. = FALSE)
  }
  if (length(ids) != length(mean)) stop("`ids` must have one value per mean.", call. = FALSE)
  known <- !is.na(mean)
  if (length(n) > 1) n <- n[known]
  if (length(items) > 1) items <- items[known]
  ids <- ids[known]
  mean <- trimws(mean[known])
  if (any(!grepl("^-?[0-9]*\\.?[0-9]+$", mean))) stop("`mean` must contain numbers with a decimal point.", call. = FALSE)
  if (!is.numeric(n) || anyNA(n) || any(n < 1 | n > 1e9) || any(n != round(n))) {
    stop("`n` must contain positive whole numbers.", call. = FALSE)
  }
  decimals <- ifelse(grepl(".", mean, fixed = TRUE), nchar(sub("^.*\\.", "", mean)), 0L)
  value <- as.numeric(mean)
  total <- rep_len(n * items, length(value))
  nearest <- round(value * total) / total
  # Any total whose mean rounds, up or down, to the reported value.
  possible <- abs(nearest - value) <= 0.5 * 10^-decimals + 1e-9
  testable <- total < 10^decimals
  signal_frame(
    "means", "1.0.0", "result", as.character(ids), observed = value, expected = nearest,
    n = total, flagged = ifelse(testable, !possible, NA),
    detail = ifelse(!testable, sprintf("not testable: any mean with %d decimals is possible", decimals),
                    ifelse(possible, "possible", "no set of whole numbers has this mean")),
    alternatives = c("The sample behind the mean may be smaller than the one reported, because of missing data.",
                     "The variable may not be made of whole numbers.",
                     "Typing or rounding errors.")
  )
}

#' @rdname fs_checks
#' @param text Text of one article.
#' @export
#' @examples
#' fs_check_pvalues("Groups differed, t(28) = 2.20, p = .036; F(1, 28) = 1.30, p = .01.")
fs_check_pvalues <- function(text) {
  check_args()
  text <- gsub("\\s+", " ", paste(utf8(text[!is.na(text)]), collapse = " "))
  text <- gsub("[\u2212\u2013]", "-", text)
  num <- "-?[0-9]*\\.?[0-9]+"
  pattern <- paste0("(?<![[:alnum:]])(t|F|r|z|\u03c7 ?2|\u03c7\u00b2|chi2|X2) ?",
                    "(?:\\( ?(", num, ")(?: ?, ?(?:N ?= ?)?(", num, "))? ?\\))? ?= ?(", num, ") ?[,;] ?",
                    "p ?([<>=]) ?([0-9]*\\.[0-9]+)")
  m <- gregexpr(pattern, text, perl = TRUE)[[1]]
  empty <- signal_frame("pvalues", "1.0.0", character(), character())
  if (m[1] == -1) return(empty)
  st <- attr(m, "capture.start")
  part <- matrix(substring(text, st, st + attr(m, "capture.length") - 1), nrow = length(m))
  half <- function(x) 0.5 * 10^-ifelse(grepl(".", x, fixed = TRUE), nchar(sub("^.*\\.", "", x)), 0)
  test <- ifelse(part[, 1] %in% c("t", "F", "r", "z"), part[, 1], "chi2")
  df1 <- suppressWarnings(as.numeric(part[, 2]))
  df2 <- suppressWarnings(as.numeric(part[, 3]))
  value <- abs(as.numeric(part[, 4]))
  p_of <- function(x) {
    x <- pmax(x, 0)
    suppressWarnings(ifelse(test == "t", 2 * stats::pt(-x, df1),
      ifelse(test == "z", 2 * stats::pnorm(-x),
        ifelse(test == "F", stats::pf(x, df1, df2, lower.tail = FALSE),
          ifelse(test == "chi2", stats::pchisq(x, df1, lower.tail = FALSE),
                 2 * stats::pt(-pmin(x, 1) * sqrt(df1 / pmax(1 - pmin(x, 1)^2, 1e-12)), df1))))))
  }
  low <- p_of(value + half(part[, 4]))
  high <- p_of(value - half(part[, 4]))
  p <- as.numeric(part[, 6])
  tol <- half(part[, 6])
  fits <- function(low, high) {
    ifelse(part[, 5] == "<", low < p, ifelse(part[, 5] == ">", high > p, low <= p + tol & high >= p - tol))
  }
  two <- fits(low, high)
  one <- test %in% c("t", "z", "r") & fits(low / 2, high / 2)
  ids <- sprintf("result %03d", seq_along(p))
  signal_frame(
    "pvalues", "1.0.0", "result", ids, regmatches(text, list(m))[[1]], observed = p, expected = p_of(value),
    n = df1 + ifelse(test == "F", df2, 0), flagged = !(two | one),
    detail = ifelse(is.na(two), "cannot be recomputed: degrees of freedom missing",
                    ifelse(two, "matches", ifelse(one, "matches as a one-tailed test",
                                                  sprintf("recomputed p = %.3g", p_of(value))))),
    alternatives = c("Corrections for multiple tests or for sphericity change the p-value.",
                     "Typing errors, or errors when the text was extracted.",
                     "The result may come from a different test from the one its notation suggests.")
  )
}

#' @rdname fs_checks
#' @param x Numbers as reported; as text if final zeros matter.
#' @param digit `"last"` or `"first"`.
#' @param alpha Significance level below which the numbers are flagged.
#' @param id Name of the set of numbers.
#' @export
#' @examples
#' set.seed(1)
#' fs_check_digits(round(rnorm(500, 50, 12), 1))
fs_check_digits <- function(x, digit = c("last", "first"), alpha = 0.001, id = "numbers") {
  check_args()
  digit <- match.arg(digit)
  s <- if (is.numeric(x)) format(x, scientific = FALSE, trim = TRUE, digits = 15) else trimws(as.character(x))
  # format() gives all numbers the same decimals, which restores final zeros.
  s <- gsub("[^0-9]", "", s[!is.na(x)])
  if (digit == "last") {
    d <- substring(s, nchar(s))
    expected <- stats::setNames(rep(0.1, 10), 0:9)
  } else {
    d <- substr(sub("^0+", "", s), 1, 1)
    expected <- stats::setNames(log10(1 + 1 / (1:9)), 1:9)
  }
  counts <- table(factor(d[nzchar(d)], names(expected)))
  n <- sum(counts)
  enough <- n > 0 && all(n * expected >= 5)
  stat <- sum((counts - n * expected)^2 / (n * expected))
  p <- stats::pchisq(stat, length(expected) - 1, lower.tail = FALSE)
  top <- names(counts)[which.max(counts / expected)]
  signal_frame(
    if (digit == "last") "last_digits" else "first_digits", "1.0.0", "dataset", id,
    observed = if (enough) p else NA_real_, statistic = if (enough) stat else NA_real_, n = n,
    flagged = if (enough) p < alpha else NA,
    detail = if (enough) sprintf("chi-squared = %.1f, p = %.2g; most in excess: %s", stat, p, top) else
      "too few numbers to test",
    alternatives = c("People round to 0 and 5, and instruments have their own resolution.",
                     "Last digits are only uniform when the numbers have several significant digits.",
                     "Benford's law needs data that span several orders of magnitude and have no limits.")
  )
}

#' @rdname fs_checks
#' @param data A data frame, without the column of identifiers.
#' @param min_columns Minimum number of columns with a value for a row to be
#'   compared.
#' @export
#' @examples
#' d <- data.frame(a = c(1.21, 3.52, 1.21, 4.03), b = c(7.7, 5.1, 7.7, 2.9), c = c(9.31, 2.2, 9.31, 8))
#' d$e <- d$a + 2
#' s <- fs_check_duplicates(d)
#' s[s$flagged, c("unit_id", "detail")]
fs_check_duplicates <- function(data, min_columns = 3) {
  check_args()
  if (!is.data.frame(data) || !ncol(data)) stop("`data` must be a data frame with columns.", call. = FALSE)
  alts <- c("Rows can repeat when variables have few values, such as sex or Likert items.",
            "Repeated exports or joins duplicate rows by mistake.",
            "Changes of unit and derived variables make one column a function of another.")
  key <- do.call(paste, c(lapply(data, as.character), sep = "\r"))
  key[rowSums(!is.na(data)) < min_columns] <- NA
  repeated <- which(!is.na(key) & key %in% key[duplicated(key)])
  first <- match(key[repeated], key)
  size <- vapply(repeated, function(i) sum(key == key[i], na.rm = TRUE), 0L)
  rows <- signal_frame("duplicates", "1.0.0", "row", sprintf("row %05d", repeated),
                       observed = size, n = size, flagged = TRUE,
                       detail = sprintf("same values in %d rows, first in row %d", size, first), alternatives = alts)
  numeric <- names(data)[vapply(data, function(v) is.numeric(v) && length(unique(stats::na.omit(v))) >= 3, NA)]
  constant <- function(v, scale) length(v) >= 3 && all(is.finite(v)) && diff(range(v)) <= 1e-8 * max(1, scale)
  found <- if (length(numeric) > 1) lapply(utils::combn(numeric, 2, simplify = FALSE), function(p) {
    ok <- stats::complete.cases(data[p])
    a <- data[[p[1]]][ok]
    b <- data[[p[2]]][ok]
    how <- if (constant(b - a, max(abs(c(a, b)), 0))) "a constant difference" else
      if (length(a) && all(a != 0) && constant(b / a, 1)) "a constant ratio"
    if (!is.null(how)) data.frame(id = paste(p, collapse = " ~ "), n = sum(ok), how = how, stringsAsFactors = FALSE)
  })
  if (length(found)) found <- do.call(rbind, found)
  columns <- if (is.null(found)) signal_frame("duplicates", "1.0.0", character(), character()) else
    signal_frame("duplicates", "1.0.0", "column_pair", found$id, n = found$n, flagged = TRUE,
                 detail = paste("the columns have", found$how), alternatives = alts)
  bind_signals(rows, columns)
}

#' @rdname fs_checks
#' @param sd Standard deviations, as text.
#' @param percentage Percentages, as text without the sign, for example
#'   `"37.5"`.
#' @export
#' @examples
#'
#' # No 18 whole numbers have this mean and this standard deviation.
#' fs_check_sds("3.44", "2.47", n = 18)[, c("flagged", "detail")]
#' # 20 people cannot give 37.5 %.
#' fs_check_percentages("37.5", n = 20)[, c("flagged", "detail")]
fs_check_sds <- function(mean, sd, n, items = 1, ids = seq_along(mean)) {
  check_args()
  if (!is.character(mean) || !is.character(sd)) {
    stop("Give `mean` and `sd` as text, for example \"3.50\", to keep their final zeros.", call. = FALSE)
  }
  k <- length(mean)
  if (length(sd) != k || length(ids) != k) stop("`mean`, `sd` and `ids` must have the same length.", call. = FALSE)
  if (!is.numeric(n) || !length(n) %in% c(1L, k) || anyNA(n) || any(n < 2 | n > 1e6 | n != round(n))) {
    stop("`n` must be whole numbers from 2, one or one per mean.", call. = FALSE)
  }
  if (!is.numeric(items) || !length(items) %in% c(1L, k) || anyNA(items) || any(items < 1 | items > 1e3 | items != round(items))) {
    stop("`items` must be positive whole numbers, one or one per mean.", call. = FALSE)
  }
  n <- rep_len(n, k)
  items <- rep_len(items, k)
  number <- "^-?[0-9]*\\.?[0-9]+$"
  known <- !is.na(mean) & !is.na(sd)
  if (any(!grepl(number, trimws(mean[known]))) || any(!grepl("^[0-9]*\\.?[0-9]+$", trimws(sd[known])))) {
    stop("`mean` and `sd` must contain numbers with a decimal point.", call. = FALSE)
  }
  result <- vapply(which(known), function(i) possible_sd(trimws(mean[i]), trimws(sd[i]), n[i], items[i]), "")
  signal_frame(
    "sds", "1.0.0", "result", as.character(ids[known]), observed = as.numeric(sd[known]), n = n[known],
    flagged = ifelse(result == "not testable", NA, result != "possible"),
    detail = c(possible = "possible", mean = "no set of whole numbers has this mean",
               sd = "no set of whole numbers has this mean and this standard deviation",
               `not testable` = "not testable: with so many cases or so few decimals almost any value is possible")[result],
    alternatives = c("The sample behind the result may be smaller than the one reported, because of missing data.",
                     "The variable may not be made of whole numbers, or it may be weighted or adjusted.",
                     "The authors may have divided by n and not by n - 1, or reported a standard error.",
                     "Typing or rounding errors.")
  )
}

# GRIMMER: the sum of whole numbers and the sum of their squares are whole and
# both even or both odd.
possible_sd <- function(mean, sd, n, items) {
  half <- function(x) 0.5 * 10^-(if (grepl(".", x, fixed = TRUE)) nchar(sub("^.*\\.", "", x)) else 0) + 1e-9
  low <- (as.numeric(mean) - half(mean)) * items * n
  high <- (as.numeric(mean) + half(mean)) * items * n
  if (high - low > 1000) return("not testable")
  totals <- if (ceiling(low) <= floor(high)) ceiling(low):floor(high) else return("mean")
  s <- as.numeric(sd) * items
  h <- half(sd) * items
  from <- (n - 1) * max(s - h, 0)^2 + totals^2 / n
  to <- (n - 1) * (s + h)^2 + totals^2 / n
  if (all(to - from >= 2)) return("not testable")
  # The most equal numbers that add up to the total give the smallest sum.
  q <- floor(totals / n)
  r <- totals - q * n
  from <- pmax(ceiling(from - 1e-6), r * (q + 1)^2 + (n - r) * q^2)
  from <- from + (from - totals) %% 2
  if (any(from <= floor(to + 1e-6))) "possible" else "sd"
}

#' @rdname fs_checks
#' @export
fs_check_percentages <- function(percentage, n, ids = seq_along(percentage)) {
  check_args()
  if (!is.character(percentage)) stop("Give `percentage` as text, for example \"37.50\", to keep its final zeros.", call. = FALSE)
  k <- length(percentage)
  if (length(ids) != k) stop("`ids` must have one value per percentage.", call. = FALSE)
  if (!is.numeric(n) || !length(n) %in% c(1L, k) || anyNA(n) || any(n < 1 | n > 1e9 | n != round(n))) {
    stop("`n` must be positive whole numbers, one or one per percentage.", call. = FALSE)
  }
  known <- !is.na(percentage)
  x <- trimws(percentage[known])
  n <- rep_len(n, k)[known]
  if (any(!grepl("^[0-9]*\\.?[0-9]+$", x))) stop("`percentage` must contain numbers with a decimal point.", call. = FALSE)
  value <- as.numeric(x)
  decimals <- ifelse(grepl(".", x, fixed = TRUE), nchar(sub("^.*\\.", "", x)), 0L)
  nearest <- 100 * round(value * n / 100) / n
  possible <- abs(nearest - value) <= 0.5 * 10^-decimals + 1e-9 & value <= 100
  testable <- n < 100 * 10^decimals | value > 100
  signal_frame(
    "percentages", "1.0.0", "result", as.character(ids[known]), observed = value, expected = nearest, n = n,
    flagged = ifelse(testable, !possible, NA),
    detail = ifelse(!testable, sprintf("not testable: with %.0f cases any value is possible", n),
                    ifelse(possible, "possible", sprintf("no count out of %.0f gives this percentage", n))),
    alternatives = c("The percentage may refer to fewer cases than the total, because of missing data.",
                     "Weighted or adjusted percentages do not follow the count.",
                     "A percentage of change can be over 100.",
                     "Typing or rounding errors.")
  )
}
