#' Duplicated images
#'
#' Finds pictures that show the same thing, wholly or in part, also when one is
#' rotated by quarter turns, mirrored, resized or a different brightness.
#' Figures are first cut into their panels along the white bands between them,
#' and text, graphs and drawings are left out. Then the fine detail of every
#' pair of panels is compared at all displacements.
#'
#' Bands of gels and blots look alike by nature, so long narrow panels need a
#' similarity of `min_strip`, which misses many copies of single bands. With the
#' figures of articles retracted for duplicated images it found few of the known
#' cases, so finding nothing means little.
#'
#' Microscopy figures often show the channels of one field side by side. Similar
#' panels in the same row or column of a figure are therefore reported with
#' `flagged = NA`: only the legend says whether they should be the same.
#'
#' @param images Paths of PNG or JPEG files (read with the packages png and
#'   jpeg), or a named list of matrices or arrays of pixels.
#' @param min_similarity Minimum correlation of the fine detail of two panels,
#'   where they overlap.
#' @param min_strip The same for panels at least 2.2 times as long as wide.
#' @param split Cut the images into panels? With `FALSE`, each image is
#'   compared whole, whatever it shows.
#' @return An `fs_signals` data frame with one row per pair of similar panels,
#'   named by the row and column of their upper left corner; the attribute
#'   `"not_screened"` has the number of images with nothing to compare.
#' @family signals
#' @seealso [fs_check_regions()] for parts copied within one picture.
#' @export
#' @examples
#' set.seed(1)
#' photo <- function() apply(matrix(runif(100 * 120), 100), 2, cumsum) %% 1
#' cells <- photo()
#' fs_check_images(list(fig1a = cells, fig2c = cells[100:1, ], fig3 = photo()))
fs_check_images <- function(images, min_similarity = 0.6, min_strip = 0.9, split = TRUE) {
  check_args()
  images <- lapply(as_images(images), function(m) unit_range(grey(m)))
  boxes <- lapply(images, function(m) {
    if (min(dim(m)) < 17 || anyNA(m)) list() else if (split) panels(m) else
      if (diff(range(m)) > 0.02) list(c(1L, nrow(m), 1L, ncol(m))) else list()
  })
  from <- rep(seq_along(images), lengths(boxes))
  box <- unlist(boxes, recursive = FALSE)
  whole <- lengths(boxes)[from] == 1L & vapply(seq_along(box), function(i) {
    all(box[[i]] == c(1L, nrow(images[[from[i]]]), 1L, ncol(images[[from[i]]])))
  }, NA)
  ids <- paste0(names(images)[from], ifelse(whole, "", vapply(box, function(b) sprintf(" [%d,%d]", b[1], b[3]), "")),
                recycle0 = TRUE)
  strip <- vapply(box, function(b) max(b[2] - b[1], b[4] - b[3]) >= 2.2 * min(b[2] - b[1], b[4] - b[3]), NA)
  detail <- lapply(seq_along(box), function(i) {
    b <- box[[i]]
    fine_detail(images[[from[i]]][b[1]:b[2], b[3]:b[4], drop = FALSE])
  })
  p <- alike_panels(detail)
  p <- p[p$similarity >= ifelse(strip[p$a] | strip[p$b], min_strip, min_similarity), , drop = FALSE]
  corner <- function(k) vapply(box, function(b) as.numeric(b[k]), 0)
  gap <- vapply(images, function(m) 0.02 * max(dim(m)), 0)[from]
  beside <- from[p$a] == from[p$b] & p$turn == 1L &
    (abs(corner(1)[p$a] - corner(1)[p$b]) < gap[p$a] | abs(corner(3)[p$a] - corner(3)[p$b]) < gap[p$a])
  changes <- c("same position", "rotated 90 degrees", "rotated 180 degrees", "rotated 270 degrees",
               "mirrored", "mirrored and rotated 90 degrees", "mirrored and rotated 180 degrees",
               "mirrored and rotated 270 degrees")
  out <- signal_frame(
    "images", "2.0.0", "image_pair", paste(ids[p$a], ids[p$b], sep = " ~ ", recycle0 = TRUE),
    observed = p$similarity, statistic = p$similarity, n = 1L, flagged = ifelse(beside, NA, TRUE),
    detail = sprintf("similarity %.2f in %.0f%% of the panel, %s%s", p$similarity, 100 * p$overlap, changes[p$turn],
                     ifelse(beside, "; aligned in one figure, perhaps two channels of the same field", "")),
    alternatives = c("The same control or field may be shown twice on purpose, and declared.",
                     "Merged and separate channels, or enlarged details, show the same field.",
                     "Consecutive sections and times of one sample look alike.",
                     "A figure may have been placed twice by mistake during production.")
  )
  attr(out, "not_screened") <- sum(lengths(boxes) == 0)
  out
}

unit_range <- function(m) if (any(abs(m) > 1, na.rm = TRUE)) m / 255 else m

# Rows (first and last) and columns of the pictures of a figure, cut again and
# again along its white bands.
panels <- function(m, min_side = 40, min_area = 6000) {
  out <- list()
  runs <- function(blank) {
    r <- rle(blank)
    end <- cumsum(r$lengths)
    b <- cbind(end - r$lengths + 1L, end)[!r$values, , drop = FALSE]
    b[b[, 2] - b[, 1] + 1 >= min_side, , drop = FALSE]
  }
  todo <- list(c(1L, nrow(m), 1L, ncol(m)))
  while (length(todo)) {
    b <- todo[[1]]
    todo <- todo[-1]
    x <- m[b[1]:b[2], b[3]:b[4], drop = FALSE]
    white <- x > 0.97
    rows <- runs(rowMeans(white) > 0.985)
    cols <- runs(colMeans(white) > 0.985)
    if (!nrow(rows) || !nrow(cols)) next
    if (nrow(rows) == 1 && nrow(cols) == 1 && all(c(rows, cols) == c(1, nrow(x), 1, ncol(x)))) {
      if (length(x) >= min_area && is_photo(x)) out[[length(out) + 1L]] <- b
      next
    }
    for (i in seq_len(nrow(rows))) for (j in seq_len(nrow(cols))) {
      todo[[length(todo) + 1L]] <- as.integer(c(b[1] + rows[i, ] - 1L, b[3] + cols[j, ] - 1L))
    }
  }
  out
}

# Photographs have little pure white and few neighbouring pixels of exactly the
# same tone; text, graphs and drawings have many.
is_photo <- function(x) {
  same <- function(d) mean(abs(d) < 0.5 / 255)
  mean(x > 0.9) <= 0.3 && max(same(x[, -1] - x[, -ncol(x)]), same(x[-1, ] - x[-nrow(x), ])) < 0.6 &&
    diff(stats::quantile(x, c(0.02, 0.98))) > 0.04
}

# Mean of the (2k + 1) x (2k + 1) pixels around each one.
blur <- function(x, k) {
  side <- function(z) {
    n <- nrow(z)
    s <- apply(rbind(0, z[c(rep(1L, k), seq_len(n), rep(n, k)), , drop = FALSE]), 2, cumsum)
    t(s[(2 * k + 2):nrow(s), , drop = FALSE] - s[1:n, , drop = FALSE]) / (2 * k + 1)
  }
  side(side(x))
}

# Detail finer than about seven pixels of a reduced copy, with equal contrast
# everywhere, so that brightness and shading do not count.
fine_detail <- function(m, area = 9216, longest = 150) {
  k <- min(1, sqrt(area / length(m)), longest / max(dim(m)))
  if (k < 1) m <- shrink(m, max(8, round(nrow(m) * k)), max(8, round(ncol(m) * k)))
  r <- m - blur(m, 3)
  r / (sqrt(blur(r^2, 3)) + 0.01)
}

# Best correlation of every pair of panels, over 8 orientations and all the
# displacements that leave at least 30 % of the smaller one in common.
alike_panels <- function(x, side = 256L) {
  none <- data.frame(a = integer(), b = integer(), similarity = numeric(), overlap = numeric(), turn = integer())
  if (length(x) < 2) return(none)
  pad <- function(m) {
    out <- matrix(0, side, side)
    out[seq_len(nrow(m)), seq_len(ncol(m))] <- m
    out
  }
  turns <- function(m) {
    turn <- function(z) t(z[nrow(z):1, , drop = FALSE])
    out <- list(m, turn(m), NULL, NULL, m[, ncol(m):1, drop = FALSE], NULL, NULL, NULL)
    for (k in c(3:4, 6:8)) out[[k]] <- turn(out[[k - 1L]])
    out
  }
  shift <- c(0:(side / 2), (1 - side / 2):-1)
  common <- function(n, k) pmax(0, pmin(n, k + shift) - pmax(0, shift))
  waves <- lapply(x, function(m) stats::fft(pad(m)))
  rows <- lapply(seq_along(x)[-1], function(j) {
    b <- turns(x[[j]])
    # Two orientations travel in one transform, as its real and imaginary parts.
    both <- lapply(1:4, function(k) Conj(stats::fft(pad(b[[k]]))) + 1i * Conj(stats::fft(pad(b[[k + 4L]]))))
    do.call(rbind, lapply(seq_len(j - 1L), function(i) {
      a <- x[[i]]
      best <- c(0, 0, 1)
      room <- lapply(b[1:2], function(z) {
        area <- outer(common(nrow(a), nrow(z)), common(ncol(a), ncol(z)))
        area[area < max(200, 0.3 * min(length(a), length(z)))] <- Inf
        area
      })
      for (k in 1:4) {
        z <- stats::fft(waves[[i]] * both[[k]], inverse = TRUE)
        for (o in c(k, k + 4L)) {
          at <- which.max((if (o == k) Re(z) else Im(z)) / room[[2L - k %% 2L]])
          down <- shift[(at - 1L) %% side + 1L]
          right <- shift[(at - 1L) %/% side + 1L]
          p <- b[[o]]
          r <- seq_len(nrow(a))
          r <- r[r > down & r <= nrow(p) + down]
          s <- seq_len(ncol(a))
          s <- s[s > right & s <= ncol(p) + right]
          if (length(r) < 8 || length(s) < 8) next
          value <- suppressWarnings(stats::cor(as.vector(a[r, s]), as.vector(p[r - down, s - right])))
          if (is.finite(value) && value > best[1]) {
            best <- c(value, length(r) * length(s) / min(length(a), length(p)), o)
          }
        }
      }
      data.frame(a = i, b = j, similarity = best[1], overlap = best[2], turn = as.integer(best[3]))
    }))
  })
  out <- do.call(rbind, rows)
  out[order(out$a, out$b), , drop = FALSE]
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
#' pixels with the texture of a photograph are compared, so letters, lines and
#' flat colours do not count, and copies are reported when many
#' neighbouring squares agree on the same displacement.
#'
#' Like [fs_check_images()], it only looks at the photographs of a figure. It
#' needs pixels that have not been altered after the copy: use original files
#' without loss, such as PNG, and not the figures of a published article, which
#' have nearly always been resized or compressed. JPEG compression, resizing,
#' rotation or retouching hide the copy; [fs_check_images()] tolerates them for
#' whole panels.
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
    m <- unit_range(grey(images[[i]]))
    if (min(dim(m)) < block || anyNA(m)) return(NULL)
    do.call(rbind, lapply(panels(m), function(b) {
      s <- square_keys(m[b[1]:b[2], b[3]:b[4], drop = FALSE], block)
      if (!is.null(s)) data.frame(image = i, row = s$row + b[1] - 1L, col = s$col + b[3] - 1L, key = s$key)
    }))
  }))
  alts <- c("Scale bars, labels, arrows and grids repeat by design.",
            "Panels can share an image on purpose, such as merged channels or one control.",
            "Images stitched from overlapping fields repeat their borders.")
  empty <- signal_frame("image_regions", "1.1.0", character(), character())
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
  if (!length(found)) return(empty)
  # A pattern that repeats matches itself at a short distance: the copy must not
  # lie on the original.
  apart <- vapply(found, function(f) {
    p <- pairs[shift == f, ]
    p$from[1] != p$to[1] || abs(p$down[1]) > diff(range(p$row)) || abs(p$right[1]) > diff(range(p$col))
  }, NA)
  found <- found[apart]
  if (!length(found)) return(empty)
  first <- match(found, shift)
  corner <- function(col) vapply(found, function(f) min(pairs[[col]][shift == f]), 0, USE.NAMES = FALSE)
  row <- corner("row")
  col <- corner("col")
  ids <- names(images)
  signal_frame(
    "image_regions", "1.1.0", "image_region",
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
  m <- unit_range(m)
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
  # Letters, lines and flat areas repeat by design: they are mostly white, or
  # most of their pixels equal the next one.
  near <- function(d) window(d < 0.5 / 255, block) / block^2
  flat <- pmax(near(cbind(abs(m[, -1] - m[, -ncol(m)]), 1)), near(rbind(abs(m[-1, ] - m[-nrow(m), ]), 1)))
  white <- window(m > 0.9, block) / block^2
  keep <- which(spread > 1e-4 & flat < 0.5 & white <= 0.3)
  if (!length(keep)) return(NULL)
  data.frame(row = (keep - 1L) %% length(rows) + 1L, col = (keep - 1L) %/% length(rows) + 1L, key = round(key[keep], 8))
}

as_images <- function(images) {
  if (is.character(images)) {
    ids <- if (anyDuplicated(basename(images))) images else basename(images)
    images <- stats::setNames(lapply(images, read_image), ids)
  }
  if (!is.list(images) || !length(images)) stop("`images` must be file paths or a list of matrices.", call. = FALSE)
  if (is.null(names(images))) names(images) <- rep("", length(images))
  unnamed <- is.na(names(images)) | names(images) == ""
  names(images)[unnamed] <- paste("image", which(unnamed))
  images
}
