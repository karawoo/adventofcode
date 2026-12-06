library("igraph")
library("purrr")
#dat <- readLines("example.txt")
dat <- readLines("input06.txt")

g <- strsplit(dat, "-") |>
  map_dfr(\(x) data.frame(from = x[[1]], to = strsplit(x[[2]], ",")[[1]])) |>
  graph_from_data_frame(directed = FALSE)

## corners have 2, nodes along edges have 3, everything else has 4
corners <- V(g)[which(degree(g) == 2)]

## grid size
n <- sqrt(vcount(g))

## 41x41 grid, 40 edges on each side. center should be 20 over and 20 in from
## each corner = 40. find every node that has distance 40 from a corner and then
## intersect - the center node should be 40 from each corner
candidates <- ego(g, order = 40, nodes = corners, mindist = 40)
Reduce(intersect, candidates)
