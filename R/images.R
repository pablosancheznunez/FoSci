#' Duplicated images
#'
#' Finds images that are nearly the same, also when one is rotated, mirrored,
#' resized or slightly brighter. Every image is reduced to 256 comparisons of
#' neighbouring areas (a perceptual hash) and all pairs are compared.
#'
#' It compares whole images: split figures into panels first. For regions
#' copied within or between images see [fs_check_regions()].
#'
#' @param images Paths of PNG or JPEG files (read with the packages png and
#'   jpeg), or a named list of matrices or arrays of pixels.
#' @param max_distance Maximum share of comparisons that may differ.
#' @return An `fs_signals` data frame with one row per pair of similar images;
#'   the attribute `"not_screened"` has the number of images that are too small
#'   or too uniform to compare.
#' @family signals
#' @export
#' @examples
#' set.seed(1)
#' blot <- matrix(runif(12 * 10), 12)[rep(1:12, each = 8), rep(1:10, each = 8)]
#' other <- matrix(runif(12 * 10), 12)[rep(1:12, each = 8), rep(1:10, each = 8)]
#' fs_check_images(list(fig1a = blot, fig2c = blot[96:1, ], fig3 = other))
fs_check_images <- function(images, max_distance = 0.1) {
  check_args()
  images <- as_images(images)
  ids <- names(images)
  hashes <- lapply(images, function(m) image_hashes(grey(m)))
  usable <- which(!vapply(hashes, is.null, NA))
  changes <- c("same position", "rotated 90 degrees", "rotated 180 degrees", "rotated 270 degrees",
               "mirrored", "mirrored and rotated 90 degrees", "mirrored and rotated 180 degrees",
               "mirrored and rotated 270 degrees")
  pairs <- if (length(usable) > 1) utils::combn(usable, 2) else matrix(0L, 2, 0)
  dist <- lapply(seq_len(ncol(pairs)), function(j) {
    colMeans(hashes[[pairs[1, j]]][, 1] != hashes[[pairs[2, j]]])
  })
  best <- vapply(dist, which.min, 0L)
  least <- vapply(dist, min, 0)
  keep <- which(least <= max_distance)
  out <- signal_frame(
    "images", "1.0.0", "image_pair", paste(ids[pairs[1, keep]], ids[pairs[2, keep]], sep = " ~ ", recycle0 = TRUE),
    observed = least[keep], statistic = 1 - least[keep], n = 256L, flagged = TRUE,
    detail = sprintf("%.0f%% alike, %s", 100 * (1 - least[keep]), changes[best[keep]]),
    alternatives = c("The same control or field may be shown twice on purpose, and declared.",
                     "Diagrams, axes and blank panels look alike.",
                     "A figure may have been placed twice by mistake during production.")
  )
  attr(out, "not_screened") <- length(images) - length(usable)
  out
}

read_image <- function(path) {
  type <- tolower(sub("^.*\\.", "", path))
  package <- switch(type, png = "png", jpg = , jpeg = "jpeg",
                    stop("Only PNG and JPEG files can be read: ", path, call. = FALSE))
  if (!file.exists(path)) stop("File not found: ", path, call. = FALSE)
  if (!requireNamespace(package, quietly = TRUE)) {
    stop("Install the package ", package, " to read this file, or give the images as matrices.", call. = FALSE)
  }
  if (package == "png") png::readPNG(path) else jpeg::readJPEG(path)
}

grey <- function(m) {
  if (length(dim(m)) == 3) {
    m <- if (dim(m)[3] >= 3) 0.299 * m[, , 1] + 0.587 * m[, , 2] + 0.114 * m[, , 3] else m[, , 1]
  }
  if (!is.matrix(m) || !is.numeric(m)) stop("Images must be numeric matrices or arrays.", call. = FALSE)
  m
}

# One column of 256 bits for each of the 8 orientations; NULL if not usable.
image_hashes <- function(m) {
  if (min(dim(m)) < 17 || anyNA(m)) return(NULL)
  turn <- function(x) t(x[nrow(x):1, , drop = FALSE])
  hash <- function(x) {
    small <- shrink(x, 16, 17)
    as.vector(small[, -1] > small[, -17])
  }
  if (diff(range(shrink(m, 16, 16))) < 0.02 * max(abs(range(m)), 1e-12)) return(NULL)
  mirrored <- m[, ncol(m):1, drop = FALSE]
  out <- vector("list", 8)
  for (k in 1:4) {
    out[[k]] <- hash(m)
    out[[k + 4]] <- hash(mirrored)
    m <- turn(m)
    mirrored <- turn(mirrored)
  }
  do.call(cbind, out)
}

# Mean of the pixels in each cell of a rows x cols grid.
shrink <- function(m, rows, cols) {
  r <- ceiling(seq_len(nrow(m)) * rows / nrow(m))
  k <- ceiling(seq_len(ncol(m)) * cols / ncol(m))
  s <- rowsum(t(rowsum(m, r)), k)
  t(s / as.vector(table(k))) / as.vector(table(r))
}

#' Copied regions in images
#'
#' Finds regions with identical pixels in two places of one image, or in two
#' images: bands, cells or background copied and pasted. All squares of `block`
#' pixels with some texture are compared, and copies are reported when many
#' neighbouring squares agree on the same displacement.
#'
#' It needs pixels that have not been altered after the copy: use original files
#' without loss, such as PNG. JPEG compression, resizing, rotation or retouching
#' hide the copy; [fs_check_images()] tolerates them for whole images.
#'
#' @inheritParams fs_check_images
#' @param block Side of the squares compared, in pixels; a multiple of 4.
#' @param min_blocks Minimum number of matching squares with the same
#'   displacement.
#' @return An `fs_signals` data frame with one row per copied region;
#'   `observed` is the number of matching squares.
#' @family signals
#' @export
#' @examples
#' set.seed(1)
#' m <- matrix(runif(120 * 120), 120)
#' m[71:110, 61:100] <- m[11:50, 11:50]
#' fs_check_regions(list(blot = m))
fs_check_regions <- function(images, block = 16, min_blocks = 50) {
  check_args()
  if (block < 8 || block %% 4 != 0) stop("`block` must be a multiple of 4, at least 8.", call. = FALSE)
  images <- as_images(images)
  squares <- do.call(rbind, lapply(seq_along(images), function(i) {
    s <- square_keys(grey(images[[i]]), block)
    if (!is.null(s)) cbind(image = i, s)
  }))
  alts <- c("Scale bars, labels, arrows and grids repeat by design.",
            "Panels can share an image on purpose, such as merged channels or one control.",
            "Images stitched from overlapping fields repeat their borders.")
  empty <- signal_frame("image_regions", "1.0.0", character(), character())
  if (is.null(squares)) return(empty)
  squares <- squares[order(squares$key, squares$image, squares$col, squares$row, method = "radix"), , drop = FALSE]
  n <- nrow(squares)
  # Equal keys are now together; compare each square with the next three.
  pairs <- do.call(rbind, lapply(1:3, function(lag) {
    if (n <= lag) return(NULL)
    a <- seq_len(n - lag)
    a <- a[squares$key[a] == squares$key[a + lag]]
    p <- squares[a, ]
    q <- squares[a + lag, ]
    d <- data.frame(from = p$image, to = q$image, row = p$row, col = p$col, down = q$row - p$row, right = q$col - p$col)
    d[d$from != d$to | pmax(abs(d$down), abs(d$right)) >= block, , drop = FALSE]
  }))
  if (is.null(pairs) || !nrow(pairs)) return(empty)
  shift <- paste(pairs$from, pairs$to, pairs$down, pairs$right)
  votes <- table(shift)
  found <- names(votes)[votes >= min_blocks]
  first <- match(found, shift)
  corner <- function(col) vapply(found, function(f) min(pairs[[col]][shift == f]), 0, USE.NAMES = FALSE)
  row <- corner("row")
  col <- corner("col")
  ids <- names(images)
  signal_frame(
    "image_regions", "1.0.0", "image_region",
    sprintf("%s [%d,%d] ~ %s [%d,%d]", ids[pairs$from[first]], as.integer(row), as.integer(col), ids[pairs$to[first]],
            as.integer(row + pairs$down[first]), as.integer(col + pairs$right[first])),
    observed = as.integer(votes[found]), statistic = as.integer(votes[found]), n = as.integer(votes[found]),
    flagged = TRUE, detail = sprintf("identical pixels at [row,column], in %d squares of %d pixels", as.integer(votes[found]), block),
    alternatives = alts
  )
}

# Position and fingerprint of every textured square of an image.
square_keys <- function(m, block) {
  if (min(dim(m)) < block || anyNA(m)) return(NULL)
  if (max(abs(m)) > 1) m <- m / 255
  # Sums over all windows of a given size, from cumulative sums.
  window <- function(x, size) {
    s <- rbind(0, apply(x, 2, cumsum))
    s <- s[(size + 1):nrow(s), , drop = FALSE] - s[1:(nrow(s) - size), , drop = FALSE]
    s <- cbind(0, t(apply(s, 1, cumsum)))
    s[, (size + 1):ncol(s), drop = FALSE] - s[, 1:(ncol(s) - size), drop = FALSE]
  }
  cell <- block / 4
  rows <- seq_len(nrow(m) - block + 1)
  cols <- seq_len(ncol(m) - block + 1)
  small <- window(m, cell) / cell^2
  key <- 0
  for (i in 0:3) for (j in 0:3) {
    key <- key + sqrt(2 + 4 * i + j) * small[rows + i * cell, cols + j * cell, drop = FALSE]
  }
  mean <- window(m, block) / block^2
  spread <- window(m^2, block) / block^2 - mean^2
  keep <- which(spread > 1e-4)
  if (!length(keep)) return(NULL)
  data.frame(row = (keep - 1L) %% length(rows) + 1L, col = (keep - 1L) %/% length(rows) + 1L, key = round(key[keep], 8))
}

as_images <- function(images) {
  if (is.character(images)) {
    ids <- if (anyDuplicated(basename(images))) images else basename(images)
    images <- stats::setNames(lapply(images, read_image), ids)
  }
  if (!is.list(images) || !length(images)) stop("`images` must be file paths or a list of matrices.", call. = FALSE)
  if (is.null(names(images))) names(images) <- paste("image", seq_along(images))
  images
}
