#' Check identifiers
#'
#' Checks the form and, where there is one, the check digit of ORCID, ROR,
#' ISSN and ISBN identifiers, and the form of DOI and ClinicalTrials.gov
#' numbers. An identifier that cannot exist was mistyped or made up. That it
#' could exist does not mean that it does.
#'
#' @param x Identifiers, with or without their web address.
#' @param type One of `"orcid"`, `"ror"`, `"issn"`, `"isbn"`, `"doi"` and
#'   `"nct"`, or one per identifier; by default it is guessed.
#' @return An `fs_signals` data frame with one row per identifier.
#' @family signals beyond articles
#' @export
#' @examples
#' s <- fs_check_identifiers(c("0000-0002-1825-0097", "0000-0002-1825-0098",
#'                             "0378-5955", "10.1000/182"))
#' s[, c("unit_label", "flagged", "detail")]
fs_check_identifiers <- function(x, type = NULL) {
  check_args()
  known <- c("orcid", "ror", "issn", "isbn", "doi", "nct")
  id <- sub("^(https?://)?(www\\.)?(dx\\.)?(orcid\\.org|ror\\.org|doi\\.org|clinicaltrials\\.gov/(ct2/show|study))/", "",
            trimws(as.character(x)), ignore.case = TRUE)
  id <- sub("^(orcid|ror|issn|isbn|doi)(-1[03])?:?\\s*(?=[0-9])", "", id, ignore.case = TRUE, perl = TRUE)
  flat <- toupper(gsub("[ -]", "", id))
  guess <- ifelse(grepl("^10\\.", id), "doi", ifelse(grepl("^NCT", flat), "nct", ifelse(
    grepl("^0[a-z0-9]{8}$", id, ignore.case = TRUE), "ror",
    c(`8` = "issn", `10` = "isbn", `13` = "isbn", `16` = "orcid")[as.character(nchar(flat))])))
  if (!is.null(type)) {
    type <- tolower(type)
    if (!all(type %in% known) || !length(type) %in% c(1L, length(x))) {
      stop("`type` must be one of: ", paste(known, collapse = ", "), ".", call. = FALSE)
    }
    guess <- rep_len(type, length(x))
  }
  guess[is.na(flat) | !nzchar(flat)] <- NA
  valid <- vapply(seq_along(flat), function(i) {
    if (is.na(guess[i])) return(NA)
    switch(guess[i], orcid = valid_orcid(flat[i]), ror = valid_ror(tolower(flat[i])), issn = valid_issn(flat[i]),
           isbn = valid_isbn(flat[i]), doi = grepl("^10\\.[0-9]{4,9}/\\S+$", id[i]), nct = grepl("^NCT[0-9]{8}$", flat[i]))
  }, NA)
  signal_frame(
    "identifiers", "1.0.0", "identifier", sprintf("identifier %05d", seq_along(flat)), as.character(x), n = 1L,
    flagged = !valid,
    detail = ifelse(is.na(valid), "type of identifier not recognised", paste(guess, ifelse(valid, "well formed", "impossible"))),
    alternatives = c("Typing errors, or errors when the text was extracted.", "The identifier may be of another type."))
}

digits <- function(x) as.integer(strsplit(x, "")[[1]])

valid_orcid <- function(x) {
  if (!grepl("^[0-9]{15}[0-9X]$", x)) return(FALSE)
  total <- 0
  for (d in digits(substr(x, 1, 15))) total <- (total + d) * 2
  check <- (12 - total %% 11) %% 11
  substr(x, 16, 16) == if (check == 10) "X" else as.character(check)
}

valid_isbn <- function(x) {
  if (grepl("^97[89][0-9]{10}$", x)) return(sum(digits(x) * rep_len(c(1, 3), 13)) %% 10 == 0)
  if (!grepl("^[0-9]{9}[0-9X]$", x)) return(FALSE)
  last <- substr(x, 10, 10)
  (sum(digits(substr(x, 1, 9)) * 10:2) + if (last == "X") 10 else as.integer(last)) %% 11 == 0
}

# Base 32 without I, L, O and U, and two check digits (ISO 7064, mod 97-10).
valid_ror <- function(x) {
  if (!grepl("^0[0-9a-hjkmnp-tv-z]{6}[0-9]{2}$", x)) return(FALSE)
  value <- match(strsplit(substr(x, 1, 7), "")[[1]], strsplit("0123456789abcdefghjkmnpqrstvwxyz", "")[[1]]) - 1
  98 - (sum(value * 32^(6:0)) * 100) %% 97 == as.integer(substr(x, 8, 9))
}

#' Check links to data and code
#'
#' Visits the web addresses that articles give for their data, code or
#' protocols and flags those that lead nowhere. `fs_extract_links()` finds the
#' addresses in a text, such as a data availability statement.
#'
#' @param urls Web addresses that begin with `http://` or `https://`.
#' @return `fs_check_links()`: an `fs_signals` data frame with one row per
#'   address. Sites that refuse automatic visits are reported but not flagged.
#' @family signals beyond articles
#' @export
#' @examples
#' fs_extract_links("Data are at https://doi.org/10.5281/zenodo.1234 (see also https://osf.io/abcd).")
#' \donttest{
#' if (curl::has_internet()) fs_check_links("https://www.r-project.org/this-page-does-not-exist")
#' }
fs_check_links <- function(urls) {
  check_args()
  urls <- unique(as.character(urls[!is.na(urls)]))
  if (!all(grepl("^https?://", urls))) stop("`urls` must begin with http:// or https://.", call. = FALSE)
  status <- vapply(urls, visit, 0L, USE.NAMES = FALSE)
  signal_frame(
    "links", "1.0.0", "link", urls, observed = status, n = 1L,
    flagged = ifelse(is.na(status) | status %in% c(404L, 410L), TRUE, ifelse(status < 400, FALSE, NA)),
    detail = ifelse(is.na(status), "the site does not answer", ifelse(status %in% c(404L, 410L), "the page does not exist",
                    ifelse(status < 400, "works", paste("the site refused the visit with code", status)))),
    alternatives = c("Pages move, and sites fail for a time: try again another day.",
                     "The data may be under embargo or need permission.",
                     "The address may be cut or misspelt in the text analysed."))
}

# HTTP status after redirections; NA when there is no answer.
visit <- function(url) {
  h <- curl::new_handle(useragent = "FoSci R package", timeout = 20, followlocation = TRUE)
  curl::handle_setheaders(h, Range = "bytes=0-1023")
  tryCatch(as.integer(curl::curl_fetch_memory(url, handle = h)$status_code), error = function(e) NA_integer_)
}

#' @rdname fs_check_links
#' @param text A character vector.
#' @return `fs_extract_links()`: a character vector of addresses, without
#'   repetitions.
#' @export
fs_extract_links <- function(text) {
  check_args()
  text <- paste(text[!is.na(text)], collapse = " ")
  found <- regmatches(text, gregexpr("https?://[^\\s<>\"'\\]}|]+", text, perl = TRUE))[[1]]
  found <- sub("[.,;:!?]+$", "", found)
  # A closing bracket belongs to the address only if it was opened in it.
  count <- function(x, bracket) nchar(gsub(paste0("[^", bracket, "]"), "", x))
  while (any(extra <- grepl("\\)$", found) & count(found, ")") > count(found, "("))) {
    found[extra] <- sub("\\)$", "", found[extra])
    found <- sub("[.,;:!?]+$", "", found)
  }
  unique(sub("[.,;:!?]+$", "", found))
}

#' Baseline tables of randomised trials
#'
#' In a randomised trial the groups differ at the start only by chance, so the
#' p-values of the baseline differences are spread evenly between 0 and 1.
#' Tables where the groups are all too alike, or all too different, are
#' unlikely to come from the randomisation described (Carlisle, 2017).
#'
#' Give one row per continuous variable. The p-values of the rows are combined
#' with Stouffer's method. Baseline variables are usually related (weight and
#' body mass index, for example), so the method allows for some correlation
#' between them. Variables with a standard deviation of zero are left out.
#'
#' Tables that look too different often give standard errors as if they were
#' standard deviations. When that reading would make the table ordinary, it is
#' not flagged (`flagged` is `NA`) and `detail` says so.
#'
#' It flagged none of 37 trials retracted with concerns about their data, so an
#' ordinary result is no proof of good data.
#'
#' @param m1,sd1,n1,m2,sd2,n2 Mean, standard deviation and size of each group.
#' @param alpha Two-sided significance level of the combined test.
#' @param correlation Average correlation assumed between variables; 0 is the
#'   original method.
#' @param min_variables With fewer variables the table is not judged.
#' @param id Name of the trial.
#' @return An `fs_signals` data frame with one row; `observed` is the combined
#'   p-value: close to 1 if the groups are too alike, close to 0 if they are
#'   too different.
#' @references Carlisle, J. B. (2017). Data fabrication and other reasons for
#'   non-random sampling in 5087 randomised, controlled trials in anaesthetic
#'   and general medical journals. *Anaesthesia*, 72(8), 944-952.
#'   \doi{10.1111/anae.13938}
#' @family signals beyond articles
#' @export
#' @examples
#' # Six variables with nearly identical groups of 50.
#' fs_check_baseline(m1 = c(54.1, 27.3, 132, 81.2, 5.61, 98.4), sd1 = c(9, 4, 15, 9, 1.2, 14), n1 = 50,
#'                   m2 = c(54.2, 27.3, 132, 81.1, 5.60, 98.5), sd2 = c(9, 4, 15, 9, 1.2, 14), n2 = 50)
fs_check_baseline <- function(m1, sd1, n1, m2, sd2, n2, alpha = 0.001, correlation = 0.1, min_variables = 5,
                              id = "trial") {
  check_args()
  d <- list(m1, sd1, n1, m2, sd2, n2)
  if (!all(vapply(d, is.numeric, NA))) stop("All values must be numbers.", call. = FALSE)
  if (!all(lengths(d) %in% c(1L, max(lengths(d))))) stop("Give one value per variable, or a single one for all.", call. = FALSE)
  if (any(is.infinite(unlist(d)))) stop("All values must be finite.", call. = FALSE)
  d <- data.frame(m1, sd1, n1, m2, sd2, n2)
  d <- d[stats::complete.cases(d), , drop = FALSE]
  if (any(d$sd1 < 0 | d$sd2 < 0 | d$n1 < 2 | d$n2 < 2)) {
    stop("Standard deviations cannot be negative and groups need at least two participants.", call. = FALSE)
  }
  if (correlation >= 1) stop("`correlation` must be less than 1.", call. = FALSE)
  d <- d[d$sd1 > 0 & d$sd2 > 0, , drop = FALSE]
  k <- nrow(d)
  enough <- k >= min_variables
  combine <- function(v1, v2) {
    t <- abs(d$m1 - d$m2) / sqrt(v1 + v2)
    p <- 2 * stats::pt(-t, (v1 + v2)^2 / (v1^2 / (d$n1 - 1) + v2^2 / (d$n2 - 1)))
    # Limits keep the exact 0 and 1 that rounded tables give from being infinite.
    z <- stats::qnorm(pmin(pmax(p, 1e-10), 0.99))
    if (k) stats::pnorm(sum(z) / sqrt(k + k * (k - 1) * correlation)) else NA_real_
  }
  combined <- combine(d$sd1^2 / d$n1, d$sd2^2 / d$n2)
  extreme <- function(p) p < alpha / 2 | p > 1 - alpha / 2
  errors <- enough && combined < alpha / 2 && !extreme(combine(d$sd1^2, d$sd2^2))
  signal_frame(
    "baseline", "1.1.0", "trial", id, observed = combined, expected = 0.5, n = k,
    flagged = if (enough && !errors) extreme(combined) else NA,
    detail = if (!enough) "too few variables to test" else
      sprintf("%d variables, combined p = %.2g: %s", k, combined,
              if (combined > 1 - alpha / 2) "groups too alike" else if (errors)
                "groups too different, unless the deviations are standard errors" else if (combined < alpha / 2) "groups too different" else "as expected by chance"),
    alternatives = c("In crossover trials the same participants are in both groups, which are then identical.",
                     "When whole schools or hospitals are randomised, or groups are not randomised, larger differences are normal.",
                     "Baseline variables are often correlated, which makes extreme results more frequent.",
                     "Stratified or minimised allocation makes the groups more alike on purpose.",
                     "Standard errors reported as standard deviations, and strong rounding, distort the test."))
}
