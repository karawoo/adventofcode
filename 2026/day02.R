wpts <- c("r", "o", "y", "g", "b", "v")
dat <- strsplit(readLines("input02.txt"), "")[[1]]

## part 1
dat2 <- c("r", dat)
dist <- c()
for (i in seq_along(dat2)) {
  dist <- c(dist, which(wpts == dat2[i]) - which(wpts == dat2[i - 1]))
}

dist[dist <= 0] <- 6 - abs(dist[dist <= 0])
sum(dist)

## part 2

ord <- c("r", "v", "b", "g", "y", "o")

dat3 <- c("r", as.character(sort(factor(dat, levels = ord))))
dist <- c()

for (i in seq_along(dat3)) {
  dist <- c(dist, which(wpts == dat3[i]) - which(wpts == dat3[i - 1]))
}

dist[dist <= 0] <- 6 - abs(dist[dist <= 0])
sum(dist)
