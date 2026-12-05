dat <- readLines("example.txt")
dat <- readLines("input05.txt")
btns <- strsplit(dat, " ")[[1]]

result <- function(x, button) {
  if (grepl("\\[[0-9]\\]", button)) {
    a <- gsub("\\[([0-9])\\]", "\\1", button)
    if (x == "0") {
      return(a)
    }
    return(paste0(x, a))
  }

  if (grepl("\\[\\*[0-9]\\]", button)) {
    a <- gsub("\\[\\*([0-9])\\]", "\\1", button)
    return(as.character(as.numeric(x) * as.numeric(a)))
  }

  if (grepl("\\[/[0-9]\\]", button)) {
    a <- gsub("\\[/([0-9])\\]", "\\1", button)
    return(as.character(floor(as.numeric(x) / as.numeric(a))))
  }

  if (grepl("\\[[0-9]->[0-9]\\]", button)) {
    a <- gsub("\\[([0-9])->([0-9])]", "\\1", button)
    b <- gsub("\\[([0-9])->([0-9])]", "\\2", button)
    return(gsub(a, b, x))
  }

  if (button == "[oct]") {
    return(as.character(as.octmode(as.numeric(x))))
  }

  if (button == "[bksp]") {
    if (nchar(x) == 1) {
      return("0")
    } else {
      gsub("^(.*).$", "\\1", x)
    }
  }
}

find_all <- function(btns, n_presses) {
  displayed <- "0"
  pressed <- c()
  for (i in seq_len(n_presses)) {
    combos <- expand.grid(x = displayed, y = btns, stringsAsFactors = FALSE)
    results <- unique(mapply(result, combos$x, combos$y))
    pressed <- c(pressed, displayed)
    displayed <- setdiff(results, pressed)
  }
  sum(as.numeric(c(pressed, displayed)))
}

## part 1
find_all(btns, 3)
