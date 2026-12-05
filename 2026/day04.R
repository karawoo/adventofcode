dat <- readLines("input04.txt") |>
  strsplit("") |>
  lapply(\(x) {
    x[x == "?"] <- NA
    x
  })

find_pattern <- function(dat) {
  for (i in seq_len(length(dat))) {
    # position indices
    pos <- (seq_along(dat) - 1) %% i + 1

    pattern <- try(
      vapply(
        split(dat, pos),
        function(x) {
          # return the unique values, omitting NA if possible, or if it's only NAs
          # then NA
          vals <- unique(na.omit(x))
          if (length(vals) == 0) {
            NA_character_
          } else {
            vals
          }
        },
        character(1)
      ),
      silent = TRUE
    )
    # return the first (shortest) pattern
    if (!inherits(pattern, "try-error")) {
      break
    }
  }
  length(pattern)
}

## part 1
dat |>
  sapply(find_pattern) |>
  sum()

## part 2
find_pattern(unlist(dat))
