dat <- readLines("input01.txt")

## part 1
prod(as.numeric(names(sort(table(dat), decreasing = TRUE)[1:3])))

## part 2
prod(as.numeric(names(sort(table(dat))[1:3])))
