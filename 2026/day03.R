library("readr")

file <- "input03.txt"

dat <- read_fwf(
  file,
  col_positions = fwf_widths(rep(1, nchar(readLines(file)[1])))
) |>
  as.matrix()

## part 1

total <- 0
for (x in seq_len(ncol(dat))) {
  for (y in seq_len(nrow(dat))) {
    if (dat[x, y] == "#") {
      if (y == ncol(dat)) {
        next
      }
      right <- dat[x, (y + 1):ncol(dat)]
      if (!"#" %in% right) {
        next
      }
      poss_corners <- which(right == "#")
      for (i in poss_corners) {
        # try() because if subscript out of bounds then it's not a square
        try(
          {
            if (
              dat[x, y + i] == "#" &&
                dat[x + i, y] == "#" &&
                dat[x + i, y + i] == "#"
            ) {
              total <- total + 1
            }
          },
          silent = TRUE
        )
      }
    }
  }
}
total

## part 2

is_square <- function(corners) {
  # corners must be in distinct places
  if (nrow(unique(corners)) != 4) {
    return(FALSE)
  }
  # pairwise distances
  dists <- sort(as.numeric(dist(corners)))

  # all all 4 sides are equal and both diagonals are equal
  length(unique(dists[1:4])) == 1 && length(unique(dists[5:6])) == 1
}

trees <- which(dat == "#", arr.ind = TRUE)
trees <- trees[order(trees[, 1]), ]

squares <- list()
for (i in seq_len(nrow(trees))) {
  current <- trees[i, ]
  if (current["col"] == ncol(dat) || current["row"] == nrow(dat)) {
    next
  }
  candidates <- trees[(i + 1):nrow(trees), ]
  ## skip if there aren't enough left for a square
  if (is.null(nrow(candidates)) || nrow(candidates) < 3) {
    next
  }
  for (j in seq_len(nrow(candidates))) {
    dist <- candidates[j, ] - current
    try(
      {
        corners <- rbind(
          current,
          current + dist,
          current + abs(rev(dist)),
          current + dist + abs(rev(dist))
        )
        if (!is_square(corners)) {
          next
        }
        if (all(dat[corners] == "#")) {
          squares <- c(squares, list(corners))
        }
      },
      silent = TRUE
    )
  }
}

lapply(squares, \(x) x[order(x[, 1], x[, 2]), ]) |>
  unique() |>
  length()
