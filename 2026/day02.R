dat <- strsplit(readLines("input02.txt"), "")[[1]]

calc_distance <- function(program) {
  wpts <- c("r", "o", "y", "g", "b", "v")
  dist <- c()
  for (i in seq_along(program)) {
    dist <- c(dist, which(wpts == program[i]) - which(wpts == program[i - 1]))
  }

  dist[dist <= 0] <- 6 - abs(dist[dist <= 0])
  sum(dist)
}

## part 1
calc_distance(c("r", dat))

## part 2
ord <- c("r", "v", "b", "g", "y", "o")
calc_distance(c("r", as.character(sort(factor(dat, levels = ord)))))
