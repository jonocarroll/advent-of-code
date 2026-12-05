#' Day 05: Rhythmic Factory
#'
#' [Rhythmic Factory](https://adventofcode.com/2026/day/5)
#'
#' @name day05
#' @rdname day05
#' @details
#'
#' **Part One**
#'
#' You exit the mountain pass and turn the corner to arrive at some kind of
#' large manufacturing facility. Although the facility produces a vast
#' assortment of useful components, what you\'re here for today is multiple
#' large tanks of [*magic smoke*]{title="    o
#'         o
#' ooo"}.
#'
#' The Elves don\'t need any help loading the [magic
#' smoke](https://en.wikipedia.org/wiki/Magic_smoke){target="_blank"} onto
#' the train, so you spend a few minutes exploring the interesting machines
#' in the facility. In one room, a group of Elves is struggling to operate
#' what appears to be a normal
#' [microwave](https://en.wikipedia.org/wiki/Microwave_oven){target="_blank"}.
#'
#' As you approach, you discover that the Elves are just trying to figure
#' out how to input the appropriate cook time for their lunch. Once you\'re
#' close enough to read the button labels, you immediately realize the
#' problem: this isn\'t actually a normal microwave at all. It\'s a *fancy
#' microwave*.
#'
#' Fancy microwaves are similar to normal microwaves. They have a screen
#' which can display digits, and they have buttons that let you input the
#' cook time. However, one important difference is that fancy microwaves
#' have *unusual buttons* (for optimized product experience ergonomics,
#' apparently).
#'
#' The screen initially displays the value `0`. The available buttons (your
#' puzzle input) might be any of the following, where `A` and `B` are
#' placeholders for numbers:
#'
#' - *`[A]`*: When pressed, appends `A` to the displayed value. (If the
#'   displayed value was `0`, it is replaced with `A` instead.) So, if the
#'   screen currently shows `0`, pushing `[3]` once would change the value
#'   to `3`, and pushing it a second time would change the value to `33`.
#' - *`[*A]`*: When pressed, multiplies the displayed value by `A`. If the
#'   screen currently shows `0`, pushing `[*11]` once would leave the value
#'   as `0`; if the screen currently shows `123`, pushing `[*11]` would
#'   change the value to `1353`.
#' - *`[/A]`*: When pressed, divides the displayed value by `A`, rounded
#'   down. If the screen currently shows `118`, pushing `[/7]` would change
#'   the value to `16`; pushing `[/7]` again would change the value to `2`.
#' - *`[A->B]`*: When pressed, replaces all instances of `A` in the
#'   displayed value with `B`. If the screen currently shows `101`, pushing
#'   `[1->8]` would change the value to `808`. If the screen currently
#'   shows `0`, pushing `[0->8]` would change the value to `8`.
#' - *`[oct]`*: When pressed, replaces the displayed value with the digits
#'   of its [octal](https://en.wikipedia.org/wiki/Octal){target="_blank"}
#'   representation. If the screen currently shows `123`, pushing `[oct]`
#'   would change the value to `173`; pushing `[oct]` a second time would
#'   change the value to `255`.
#' - *`[bksp]`*: When pressed, removes the rightmost digit of the displayed
#'   value. (If the displayed value only had one digit, the value becomes
#'   `0` instead.) If the screen currently shows `26`, pushing `[bksp]`
#'   would change the value to `2`; pushing `[bksp]` a second time would
#'   change the value to `0`, and pushing `[bksp]` again would leave the
#'   value as `0`.
#'
#' Rather than call you every time they want to cook something in the
#' microwave, the Elves would like to know *every number that they can
#' reach with at most three button presses* (starting from the screen
#' displaying `0`).
#'
#' For example, suppose the fancy microwave had these buttons:
#'
#'     [9] [*9] [/2] [1->9] [oct] [bksp]
#'
#' Starting from `0`, you could obtain the following numbers with *at most
#' three button presses* (where each number is followed by an example
#' method to obtain it):
#'
#'     0: (no buttons pushed)
#'     1: [9][oct][bksp]
#'     2: [9][/2][/2]
#'     4: [9][/2]
#'     5: [9][oct][/2]
#'     8: [9][*9][bksp]
#'     9: [9]
#'     11: [9][oct]
#'     13: [9][oct][oct]
#'     36: [9][/2][*9]
#'     40: [9][*9][/2]
#'     49: [9][9][/2]
#'     81: [9][*9]
#'     89: [9][*9][1->9]
#'     99: [9][9]
#'     119: [9][oct][9]
#'     121: [9][*9][oct]
#'     143: [9][9][oct]
#'     729: [9][*9][*9]
#'     819: [9][*9][9]
#'     891: [9][9][*9]
#'     999: [9][9][9]
#'
#' The sum of all of these numbers (counting each distinct number only
#' once) is *`4268`*.
#'
#' Considering just the buttons on the Elves\' fancy microwave, *what is
#' the sum of every number reachable in at most three button presses?*
#'
#' **Part Two**
#' Sometimes, when their code is
#' [compiling](https://xkcd.com/303/){target="_blank"}, the Elves have time
#' for *more* than three button presses. They\'d like to know *every*
#' number they can make using the buttons on the fancy microwave.
#'
#' Of course, even fancy microwaves have limits, regardless of what the
#' fancy salespeople want you to believe. In this case, the fancy
#' microwave\'s screen can only display *at most four digits*. As a safety
#' feature, if a button would cause the value displayed by the screen to
#' exceed four digits, that button instead *does nothing*.
#'
#' So, if the displayed value were `4096`, pushing `[*2]` would change the
#' value to `8192`. However, pushing `[*2]` while the screen shows `8192`
#' would have no effect, leaving the displayed value as `8192`.
#'
#' Consider the above example again. Starting from `0`, you could obtain
#' many different numbers with *any number of button presses*. The sum of
#' every distinct number you could obtain is *`35332647`*.
#'
#' *What is the sum of every number reachable in any number of button
#' presses?*
#'
#' @param x some data
#' @return For Part One, `f05a(x)` returns .... For Part Two,
#'   `f05b(x)` returns ....
#' @export
#' @examples
#' f05a(example_data_05())
#' f05b()
f05a <- function(x) {
  ops <- trimws(gsub("[", "", strsplit(x, "\\]")[[1]], fixed = TRUE))
  sum(as.integer(presses(ops)))
}

presses <- function(x) {
  nums <- c()

  g <- data.frame(a = x)
  g$res <- NA
  for (r in seq_len(nrow(g))) {
    g[r, "res"] <- doit(sapply(unlist(g[r, 1]), classify, simplify = FALSE))
  }
  nums <- c(nums, g$res)

  g <- expand.grid(a = x, b = x)
  g$res <- NA
  for (r in seq_len(nrow(g))) {
    g[r, "res"] <- doit(sapply(unlist(g[r, 1:2]), classify, simplify = FALSE))
  }
  nums <- c(nums, g$res)

  g <- expand.grid(a = x, b = x, c = x)
  g$res <- NA
  for (r in seq_len(nrow(g))) {
    g[r, "res"] <- doit(sapply(unlist(g[r, 1:3]), classify, simplify = FALSE))
  }
  nums <- c(nums, g$res)

  unique(nums)
}

doit <- function(x) {
  ans <- "0"
  for (op in seq_along(x)) {
    if (ans == "0") {
      if (x[[op]][1] == "concat") {
        ans <- as.character(x[[op]][2])
        next
      } else if (x[[op]][1] == "del") {
        ans <- "0"
        next
      }
    } else if (nchar(ans) == 1 && x[[op]][1] == "del") {
      ans <- "0"
      next
    }
    if (x[[op]][1] == "mult") {
      ans <- as.character(as.integer(ans) * as.integer(x[[op]][2]))
    } else if (x[[op]][1] == "concat") {
      ans <- paste0(ans, x[[op]][2])
    } else if (x[[op]][1] == "div") {
      ans <- as.character(floor(as.integer(ans) / (as.integer(x[[op]][2]))))
    } else if (x[[op]][1] == "del") {
      ans <- substr(ans, 1, nchar(ans) - 1)
    } else if (x[[op]][1] == "oct") {
      ans <- as.character(as.octmode(as.integer(ans)))
    } else if (x[[op]][1] == "rep") {
      ans <- gsub(x[[op]][2], x[[op]][3], ans)
    }
  }
  ans
}

doit2 <- function(x, ans) {
  op <- 1
  if (ans == "0") {
    if (x[[op]][1] == "concat") {
      ans <- as.character(x[[op]][2])
      return(ans)
    } else if (x[[op]][1] == "del") {
      ans <- "0"
      return(ans)
    }
  } else if (nchar(ans) == 1 && x[[op]][1] == "del") {
    ans <- "0"
    return(ans)
  }
  if (x[[op]][1] == "mult") {
    ans <- as.character(as.integer(ans) * as.integer(x[[op]][2]))
  } else if (x[[op]][1] == "concat") {
    ans <- paste0(ans, x[[op]][2])
  } else if (x[[op]][1] == "div") {
    ans <- as.character(floor(as.integer(ans) / (as.integer(x[[op]][2]))))
  } else if (x[[op]][1] == "del") {
    ans <- substr(ans, 1, nchar(ans) - 1)
  } else if (x[[op]][1] == "oct") {
    ans <- as.character(as.octmode(as.integer(ans)))
  } else if (x[[op]][1] == "rep") {
    ans <- gsub(x[[op]][2], x[[op]][3], ans)
  }
  ans
}

classify <- function(x) {
  if (grepl("*", x, fixed = TRUE)) {
    return(c("mult", sub("*", "", x, fixed = TRUE)))
  }
  if (grepl("/", x, fixed = TRUE)) {
    return(c("div", sub("/", "", x, fixed = TRUE)))
  }
  if (grepl("bksp", x, fixed = TRUE)) {
    return(c("del"))
  }
  if (grepl("oct", x, fixed = TRUE)) {
    return(c("oct"))
  }
  if (grepl("->", x, fixed = TRUE)) {
    return(c("rep", strsplit(as.character(x), "")[[1]][c(1, 4)]))
  }
  return(c("concat", as.character(x)))
}

#' @rdname day05
#' @export
f05b <- function(x) {
  ops <- trimws(gsub("[", "", strsplit(x, "\\]")[[1]], fixed = TRUE))
  newnums <- as.integer(presses(ops)) + 1L
  possible <- vector(length = 10000)
  possible[newnums] <- TRUE
  done <- FALSE
  prevlen <- sum(possible)
  while (!done) {
    for (v in as.character(which(possible) - 1)) {
      for (o in sapply(unlist(ops), classify, simplify = FALSE)) {
        newnums <- as.integer(doit2(list(o), v))
        newnums <- newnums[newnums < 10000]
        possible[newnums + 1] <- TRUE
      }
    }
    done <- sum(possible) == prevlen
    prevlen <- sum(possible)
  }
  sum(which(possible) - 1)
}


f05_helper <- function(x) {}


#' @param example Which example data to use (by position or name). Defaults to
#'   1.
#' @rdname day05
#' @export
example_data_05 <- function(example = 1) {
  l <- list(
    a = c()
  )
  l[[example]]
}
