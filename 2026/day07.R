library("stringr")

dat <- readLines("example.txt")
dat <- readLines("input07.txt")

pt1 <- str_extract(
  dat[str_detect(dat, "^SHOVEL")],
  "SHOVEL is between ([A-Z]+) and ([A-Z]+)",
  group = 1
)
pt2 <- str_extract(
  dat[str_detect(dat, "^SHOVEL")],
  "SHOVEL is between ([A-Z]+) and ([A-Z]+)",
  group = 2
)

# find the set of letters that will get us back to one with a known position

find_sequence <- function(pt, dat) {
  sequence <- c()
  loc <- dat[str_detect(dat, paste0("^", pt, " "))]
  if (str_detect(loc, "at [0-9]+,[0-9]+$")) {
    return(str_extract(loc, "at ([0-9]+,[0-9]+)$", group = 1))
  }
  if (str_detect(loc, "between")) {
    a <- str_extract(loc, " ([A-Z]+) ", group = 1)
    b <- str_extract(loc, "[A-Z]+$")

    return(find_halfway(find_sequence(a, dat), find_sequence(b, dat)))
  }
  if (str_detect(loc, "from")) {
    coords <- str_extract(loc, "[-+][0-9]+,[-+][0-9]+")
    source <- str_extract(loc, "[A-Z]+$")
    return(move(coords, find_sequence(source, dat)))
  }
}

find_halfway <- function(a, b) {
  coords <- as.numeric(str_split_1(move(a, b), ",")) / 2
  paste0(coords, collapse = ",")
}

move <- function(dir, start) {
  coords <- as.numeric(str_split_1(dir, ",")) +
    as.numeric(str_split_1(start, ","))
  paste0(coords, collapse = ",")
}

find_halfway(find_sequence(pt1, dat), find_sequence(pt2, dat))
