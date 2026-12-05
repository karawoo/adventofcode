dat <- readLines("input05.txt")
btns <- strsplit(dat, " ")[[1]]

`%4%` <- function(result, x) {
  if (nchar(result) <= 4) result else x
}

result <- function(x, button) {
  if (grepl("\\[[0-9]\\]", button)) {
    a <- gsub("\\[([0-9])\\]", "\\1", button)
    if (x == "0") {
      return(a)
    }
    return(paste0(x, a) %4% x)
  }

  if (grepl("\\[\\*[0-9]\\]", button)) {
    a <- gsub("\\[\\*([0-9])\\]", "\\1", button)
    return(as.character(as.numeric(x) * as.numeric(a)) %4% x)
  }

  if (grepl("\\[/[0-9]\\]", button)) {
    a <- gsub("\\[/([0-9])\\]", "\\1", button)
    return(as.character(floor(as.numeric(x) / as.numeric(a))) %4% x)
  }

  if (grepl("\\[[0-9]->[0-9]\\]", button)) {
    a <- gsub("\\[([0-9])->([0-9])]", "\\1", button)
    b <- gsub("\\[([0-9])->([0-9])]", "\\2", button)
    return(gsub(a, b, x))
  }

  if (button == "[oct]") {
    return(as.character(as.octmode(as.numeric(x))) %4% x)
  }

  if (button == "[bksp]") {
    if (nchar(x) == 1) {
      return("0")
    } else {
      gsub("^(.*).$", "\\1", x)
    }
  }
}

## Iterate and find the next possible displayed numbers. If we've seen a number
## already, there's no need to press it again, so keep track of the ones we've
## already encountered.
find_all <- function(btns, n = 3) {
  displayed <- "0"
  pressed <- c()
  n_presses <- 0
  repeat {
    n_presses <- n_presses + 1
    combos <- expand.grid(x = displayed, y = btns, stringsAsFactors = FALSE)
    results <- unique(mapply(result, combos$x, combos$y))
    pressed <- c(pressed, displayed)
    displayed <- setdiff(results, pressed)
    if (length(displayed) == 0 | isTRUE(n_presses == n)) {
      break
    }
  }
  sum(as.numeric(c(pressed, displayed)))
}

## part 1
find_all(btns, 3)

## part 2
find_all(btns, Inf)
