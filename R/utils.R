`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a

utc_now <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

# Evidence levels of the metascience vocabulary (vocabulary_version 0.2.0).
evidence_levels <- c("signal", "pattern", "documentary", "established")

na_chr <- function(x) if (is.null(x) || length(x) == 0L) NA_character_ else as.character(x[[1]])
na_int <- function(x) if (is.null(x) || length(x) == 0L) NA_integer_ else as.integer(x[[1]])
na_lgl <- function(x) if (is.null(x) || length(x) == 0L) NA else as.logical(x[[1]])

extdata_csv <- function(file) {
  utils::read.csv(system.file("extdata", file, package = "FoSci"), encoding = "UTF-8",
                  stringsAsFactors = FALSE)
}

html_escape <- function(x) {
  x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}

# Wilson score interval for k successes in n trials.
wilson <- function(k, n, conf = 0.95) {
  if (!is.numeric(conf) || length(conf) != 1L || is.na(conf) || conf <= 0 || conf >= 1) {
    stop("`conf` must be between 0 and 1.", call. = FALSE)
  }
  z <- stats::qnorm(1 - (1 - conf) / 2)
  p <- ifelse(n > 0, k / n, NA_real_)
  centre <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  # Exact limits at 0 and n, where rounding could leave a tiny positive value.
  list(lower = ifelse(k == 0, 0, centre - half), upper = ifelse(k == n, 1, centre + half))
}

robust_z <- function(x) {
  s <- stats::mad(x)
  if (!is.finite(s) || s == 0) s <- stats::sd(x)
  if (!is.finite(s) || s == 0) return(rep(0, length(x)))
  (x - stats::median(x)) / s
}

# Connected components of an undirected graph given as an edge list.
components <- function(nodes, from, to) {
  # Works with positions in an order that is the same on every computer.
  sorted <- sort(unique(nodes), method = "radix")
  parent <- seq_along(sorted)
  find <- function(x) {
    while (parent[x] != x) x <- parent[x]
    x
  }
  from <- match(from, sorted)
  to <- match(to, sorted)
  for (i in seq_along(from)) {
    a <- find(from[i])
    b <- find(to[i])
    if (a != b) parent[max(a, b)] <- min(a, b)
  }
  sorted[vapply(match(nodes, sorted), find, 0L)]
}

# One row per signal; the columns every signal function returns.
signal_frame <- function(signal, method_version, unit_type, unit_id, unit_label = NA_character_,
                         observed = NA_real_, expected = NA_real_, statistic = NA_real_,
                         n = NA_integer_, flagged = NA, detail = NA_character_,
                         alternatives = character()) {
  n_rows <- length(unit_id)
  if (!n_rows) {
    out <- data.frame(signal = character(), method_version = character(), unit_type = character(),
                      unit_id = character(), unit_label = character(), observed = numeric(),
                      expected = numeric(), statistic = numeric(), n = integer(), flagged = logical(),
                      evidence_level = character(), detail = character(), alternatives = character(),
                      stringsAsFactors = FALSE)
    return(structure(out, class = c("fs_signals", "data.frame"), computed = signal))
  }
  out <- data.frame(signal = signal, method_version = method_version, unit_type = unit_type,
                    unit_id = unit_id, unit_label = unit_label, observed = observed,
                    expected = expected, statistic = statistic, n = as.integer(n),
                    flagged = flagged, evidence_level = "signal", detail = detail,
                    alternatives = paste(alternatives, collapse = " | "), stringsAsFactors = FALSE)
  # Never ordered by score: by unit identifier only.
  out <- out[order(out$unit_id, method = "radix"), , drop = FALSE]
  rownames(out) <- NULL
  structure(out, class = c("fs_signals", "data.frame"), computed = signal)
}

# Text as valid UTF-8. Bytes that are not UTF-8 are read as Latin-1, the usual
# encoding of old exports.
utf8 <- function(x) {
  x <- enc2utf8(as.character(x))
  bad <- !is.na(x) & !validUTF8(x)
  x[bad] <- iconv(x[bad], "latin1", "UTF-8")
  x
}

# Checks the arguments of the function that calls it against their defaults: a
# number, TRUE or FALSE, or one of several options. So every function explains
# a wrong argument in the same words.
check_args <- function() {
  defaults <- formals(sys.function(-1))
  env <- parent.frame()
  shares <- c("conf", "alpha", "share", "max_share", "min_share", "threshold")
  for (name in setdiff(names(defaults), "...")) {
    if (identical(defaults[[name]], quote(expr = ))) {
      if (eval(call("missing", as.name(name)), env)) stop("`", name, "` is missing.", call. = FALSE)
      default <- NULL
    } else {
      # Only constants say what is expected, not defaults computed from others.
      default <- defaults[[name]]
      if (is.call(default) && !identical(default[[1]], quote(c))) default <- NULL
      default <- if (is.name(default)) tryCatch(eval(default, baseenv()), error = function(e) NULL) else eval(default, baseenv())
    }
    value <- get(name, envir = env)
    problem <- if (is.function(value)) "cannot be a function"
      else if (name == "items") NULL
      else if (is.numeric(default) && length(default) == 1L && !inherits(default, "Date")) {
        if (!is.numeric(value) || length(value) != 1L || is.na(value) || value < 0) "must be one number, zero or more"
        else if (is.infinite(value) && name %in% c("seed", "n_works", "block")) "must be finite"
        else if (name %in% shares && value > 1) "must be a number between 0 and 1"
      } else if (is.logical(default) && length(default) == 1L && !is.na(default)) {
        if (!isTRUE(value) && !identical(value, FALSE)) "must be TRUE or FALSE"
      } else if (is.character(default) && length(default) > 1L) {
        if (!is.character(value) || !length(value) || anyNA(value) || !all(value %in% default)) {
          paste0("must be one of: ", paste0("\"", default, "\"", collapse = ", "))
        }
      } else if (is.character(default) && length(default) == 1L && !is.na(default)) {
        if (!is_string(value)) "must be a string"
      }
    if (!is.null(problem)) stop("`", name, "` ", problem, ".", call. = FALSE)
  }
}

is_string <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)

check_signals <- function(signals) {
  if (!inherits(signals, "fs_signals")) stop("`signals` must be an fs_signals data frame.", call. = FALSE)
}

# Stops unless `x` is one number between 0 and 1.
check_share <- function(x, name) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || x <= 0 || x > 1) {
    stop("`", name, "` must be a number between 0 and 1.", call. = FALSE)
  }
}

# Is a count higher than chance allows? Exact binomial test, because intervals
# are too permissive when counts are small.
above_chance <- function(k, n, p0, conf) {
  if (!is.numeric(conf) || length(conf) != 1L || is.na(conf) || conf <= 0 || conf >= 1) {
    stop("`conf` must be between 0 and 1.", call. = FALSE)
  }
  stats::pbinom(k - 1, n, p0, lower.tail = FALSE) < 1 - conf
}

# Lower-case DOI without resolver prefix; blanks and placeholders become NA.
clean_doi <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- sub("^(https?://(dx\\.)?doi\\.org/|doi:\\s*)", "", x)
  x[!grepl("^10\\.", x)] <- NA_character_
  x
}

# Plain comparable text: no tags, punctuation or case; letters of any script.
plain_text <- function(x) {
  x <- gsub("<[^>]+>", " ", utf8(x))
  x <- tolower(gsub("[^[:alnum:]]+", " ", x))
  trimws(x)
}

# Pairs of sets whose Jaccard similarity reaches a threshold. `sets` is a list
# of vectors without duplicates; the result has columns a < b and similarity.
similar_pairs <- function(sets, threshold) {
  check_share(threshold, "threshold")
  none <- data.frame(a = integer(), b = integer(), similarity = numeric())
  size <- lengths(sets)
  n <- length(sets)
  if (n < 2 || !sum(size)) return(none)
  items <- unlist(sets, use.names = FALSE)
  id <- match(items, unique(items))
  doc <- rep(seq_len(n), size)
  shared <- tabulate(id)[id] > 1L
  if (!any(shared)) return(none)
  postings <- split(doc[shared], id[shared])
  ids <- split(match(id[shared], as.integer(names(postings))), factor(doc[shared], seq_len(n)))
  out <- lapply(seq_len(n - 1L), function(i) {
    d <- unlist(postings[ids[[i]]], use.names = FALSE)
    d <- d[d > i]
    if (!length(d)) return(NULL)
    common <- tabulate(d, n)
    b <- which(common > 0L)
    s <- common[b] / (size[i] + size[b] - common[b])
    if (!any(s >= threshold)) return(NULL)
    data.frame(a = i, b = b[s >= threshold], similarity = s[s >= threshold])
  })
  out <- do.call(rbind, out)
  if (is.null(out)) none else out
}

# Groups of at least `min_cluster` linked items, from the pairs above.
similar_groups <- function(pairs, min_cluster) {
  none <- data.frame(item = integer(), group = integer(), size = integer(), similarity = numeric())
  if (!nrow(pairs)) return(none)
  nodes <- as.character(sort(unique(c(pairs$a, pairs$b))))
  comp <- components(nodes, as.character(pairs$a), as.character(pairs$b))
  size <- as.integer(table(comp)[comp])
  keep <- size >= min_cluster
  if (!any(keep)) return(none)
  item <- as.integer(nodes[keep])
  data.frame(item = item, group = match(comp[keep], unique(comp[keep])), size = size[keep],
             similarity = vapply(item, function(m) mean(pairs$similarity[pairs$a == m | pairs$b == m]), 0))
}

# Which phrases occur in which texts: one row per text and phrase. Spaces also
# match line breaks and hyphens.
phrase_hits <- function(text, phrases) {
  text <- tolower(gsub("[\u2018\u2019]", "'", utf8(text)))
  phrases <- tolower(phrases)
  out <- lapply(which(!is.na(phrases) & nzchar(trimws(phrases))), function(j) {
    p <- gsub("([][{}().+*^$|\\\\?])", "\\\\\\1", trimws(phrases[j]))
    p <- gsub("[ -]+", "[\\\\s-]+", p)
    i <- grep(paste0("(?<!\\w)", p, "(?!\\w)"), text, perl = TRUE)
    if (length(i)) data.frame(text = i, phrase = j)
  })
  out <- do.call(rbind, out)
  if (is.null(out)) return(data.frame(text = integer(), phrase = integer()))
  out[order(out$text, out$phrase, method = "radix"), , drop = FALSE]
}

# Records that are notices about other works, not works.
is_notice <- function(type) {
  tolower(type) %in% c("retraction", "erratum", "correction", "corrigendum", "expression-of-concern",
                       "withdrawal", "removal", "paratext", "peer-review")
}

work_text <- function(works, columns = c("title", "abstract", "full_text")) {
  columns <- intersect(columns, names(works))
  parts <- lapply(works[columns], function(x) ifelse(is.na(x), "", as.character(x)))
  trimws(do.call(paste, parts))
}
