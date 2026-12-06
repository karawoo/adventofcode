library("igraph")
library("purrr")
dat <- readLines("input06.txt")

g <- strsplit(dat, "-") |>
  map_dfr(\(x) data.frame(from = x[[1]], to = strsplit(x[[2]], ",")[[1]])) |>
  graph_from_data_frame(directed = FALSE)

## part 1

## corners have 2, nodes along side of grid have 3, everything else has 4
corners <- V(g)[which(degree(g) == 2)]

## grid size
n <- sqrt(vcount(g))

## 41x41 grid, 40 edges on each side. center should be 20 over and 20 in from
## each corner = 40. find every node that has distance 40 from a corner and then
## intersect - the center node should be 40 from each corner
candidates <- ego(g, order = 40, nodes = corners, mindist = 40)
Reduce(intersect, candidates)

## part 2

pts <- list(
  c(
    x = 47,
    y = 30,
    # distance is # of edges, not nodes, so subtract 1 from path length
    dist = length(shortest_paths(g, "1", "2026")$vpath[[1]]) - 1
  ),
  c(
    x = 29,
    y = 59,
    dist = length(shortest_paths(g, "2", "2026")$vpath[[1]]) - 1
  ),
  c(
    x = 56,
    y = 35,
    dist = length(shortest_paths(g, "3", "2026")$vpath[[1]]) - 1
  )
)

## rotate coordinates
u_range <- function(x, y, d) {
  data.frame(min = x + y - d, max = x + y + d)
}
v_range <- function(x, y, d) {
  data.frame(min = x - y - d, max = x - y + d)
}

ranges_u <- map_dfr(pts, \(x) u_range(x["x"], x["y"], x["dist"]))
ranges_v <- map_dfr(pts, \(x) v_range(x["x"], x["y"], x["dist"]))

range_u <- c(max(ranges_u$min), min(ranges_u$max))
range_v <- c(max(ranges_v$min), min(ranges_v$max))

candidates <- list()
i <- 1
for (u in seq(range_u[1], range_u[2])) {
  for (v in seq(range_v[1], range_v[2])) {
    x <- (u + v) / 2
    y <- (u - v) / 2
    ## skip points not on whole numbers
    if (x %% 1 != 0 || y %% 1 != 0) {
      next
    }
    candidates[[i]] <- c(x = x, y = y)
    i <- i + 1
  }
}

## find closest of the 3 anchor points
closest <- pts |>
  map(pluck, "dist") |>
  which.min()

## how many paths exist from this point to 2026?
n_paths <- length(all_shortest_paths(g, as.character(closest), "2026")$vpaths)

## find number of paths from anchor point 1 to each of the candidates
find_n_paths <- function(candidate, anchor) {
  dx <- abs(candidate[["x"]] - anchor[["x"]])
  dy <- abs(candidate[["y"]] - anchor[["y"]])
  # find # of combinations that would satisfy this dx and dy
  choose(dx + dy, dx)
}

## the right one is whatever point would have 8 possible paths from anchor point
## 1 to that coordinate, since `length(all_shortest_paths(...))` was 8
expected <- map_dbl(candidates, find_n_paths, pts[[1]])
candidates[which(expected == 8)]
