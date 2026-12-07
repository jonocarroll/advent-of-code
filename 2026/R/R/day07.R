#' Day 07: Lava Flows
#'
#' [Lava Flows](https://adventofcode.com/2026/day/7)
#'
#' @name day07
#' @rdname day07
#' @details
#'
#' **Part One**
#'
#' The Elves bring the train to a stop at the base of a large volcano. An
#' entire barrel of *quantum uncertainty* has been buried here under the
#' ash and volcanic rock for security reasons.
#'
#' For additional security reasons (and definitely not just because the Elf
#' responsible for bringing the shovel forgot to bring the shovel), the
#' Elves didn\'t bring the shovel.
#'
#' Fortunately, there is an emergency backup shovel nearby, which can be
#' found by following the very convenient emergency backup shovel *location
#' instructions* (your puzzle input) that one of the Elves keeps taped to
#' the inside of his hat at all times.
#'
#' The location instructions describe a set of 2D *locations*, each named
#' by a unique sequence of capital letters. The locations are described in
#' the following ways:
#'
#' - *`X is at 123,456`* means that location `X` is at coordinates
#'   `123,456`.
#' - *`Y is -2,+8 from X`* means that location `Y`\'s coordinates can be
#'   found by starting at location `X` and then going `-2,+8` from there.
#'   (So, if `X` were at `123,456`, then `Y` would be at `121,464`.)
#' - *`Z is between X and Y`* means that location `Z` is *exactly halfway
#'   between* locations `X` and `Y`. (So, if `X` were at `123,456` and `Y`
#'   were at `121,464`, then `Z` would be at `122,460`.)
#'
#' For example:
#'
#'     A is at 10606,13707
#'     B is +17,-161 from A
#'     C is -91,+60 from D
#'     E is at 10379,13888
#'     G is +0,-0 from H
#'     SHOVEL is between F and C
#'     F is at 9960,13817
#'     D is between E and B
#'
#' You can find the `SHOVEL` by following the instructions as necessary:
#'
#' - `SHOVEL` is between `F` and `C`. `F` is at `9960,13817`, but `C` is
#'   unknown.
#' - `C` is `-91,+60` from `D`, but the location of `D` is unknown.
#' - `D` is between `E` (at `10379,13888`) and `B` (unknown).
#' - `B` is `+17,-161` from `A` (which is at `10606,13707`). So, `B` must
#'   be at `10623,13546`.
#' - Now that `B` and `E` are known, `D` must be exactly halfway between
#'   them at `10501,13717`.
#' - That means `C` must be at `10410,13777` (`-91,+60` from `D`).
#' - Since `SHOVEL` is exactly halfway between `F` (`9960,13817`) and `C`,
#'   `SHOVEL` must be at `10185,13797`.
#'
#' So, in this example, the `SHOVEL` is at *`10185,13797`*.
#'
#' As he hands you the document from the inside of his hat, the Elf warns
#' you to be careful; there are a lot of extra unrelated instructions in
#' there for non-shovel things. *What are the coordinates of the `SHOVEL`?*
#'
#' **Part Two**
#' The Elves excitedly locate the shovel under a pile of excellent
#' [metamorphic
#' rocks](https://en.wikipedia.org/wiki/Metamorphic_rock){target="_blank"}!
#' Unfortunately, there\'s another problem.
#'
#' As an even further layer of security, the Elves *also* don\'t actually
#' know [where]{title="However, the Elves *do* know its momentum!"} the
#' barrel of quantum uncertainty was buried.
#'
#' Fortunately, the Elf who gave you the instructions remembers one
#' important detail: they buried it under a giant `X`.
#'
#' Check your location instructions again. *What are the coordinates of the
#' `X`?*
#'
#' @param x some data
#' @return For Part One, `f07a(x)` returns .... For Part Two,
#'   `f07b(x)` returns ....
#' @export
#' @examples
#' f07a(example_data_07())
#' f07b()
f07a <- function(x) {
  stack <- lapply(x, parse)
  pos(stack, "SHOVEL")
}

pos <- function(stack, label) {
  # message(label)
  id <- which(purrr::map(stack, 1) == label)
  if (!length(id)) {
    stop()
  }
  this <- stack[[id]]
  if (this[[2]] == "between") {
    return((pos(stack, this[[3]][[1]]) + pos(stack, this[[3]][[2]])) / 2)
  } else if (this[[2]] == "at") {
    res <- c(this[[3]][[1]], this[[3]][[2]])
    # message(" is at ", res[1], ",", res[2])
    return(res)
  } else if (this[[2]] == "from") {
    res <- pos(stack, this[[3]][[3]]) + c(this[[3]][[1]], this[[3]][[2]])
    # message("following ", this[[3]][[3]])
    return(res)
  }
}

pos2 <- function(stack, label, d) {
  # message(label)
  if (!is.na(d[label, "val"])) {
    return(d[label, "val"])
  }
  id <- which(purrr::map(stack, 1) == label)
  this <- stack[[id]]
  if (this[[2]] == "between") {
    return((pos(stack, this[[3]][[1]]) + pos(stack, this[[3]][[2]])) / 2)
  } else if (this[[2]] == "at") {
    res <- c(this[[3]][[1]], this[[3]][[2]])
    # message(" is at ", res[1], ",", res[2])
    return(res)
  } else if (this[[2]] == "from") {
    res <- pos(stack, this[[3]][[3]]) + c(this[[3]][[1]], this[[3]][[2]])
    # message("following ", this[[3]][[3]])
    return(res)
  }
}

parse <- function(x) {
  d <- ""
  if (grepl("between", x, fixed = T)) {
    op <- "between"
    p <- sub(" is between.*$", "", x)
    tmp <- sub("^ is between ", "", x)
    a <- sub("^.*between ", "", sub(" and.*$", "", tmp))
    b <- sub("^.*and ", "", tmp)
  } else if (grepl("is at", x, fixed = TRUE)) {
    op <- "at"
    p <- sub(" is at.*$", "", x)
    tmp <- strsplit(sub("^.* is at ", "", x), ",")[[1]]
    a <- as.integer(tmp[1])
    b <- as.integer(tmp[2])
  } else if (grepl("from", x, fixed = TRUE)) {
    op <- "from"
    p <- sub(" is .*from.*$", "", x)
    tmp <- strsplit(sub(" from .*$", "", sub("^.*is ", "", x)), ",")[[1]]
    a <- as.integer(tmp[1])
    b <- as.integer(tmp[2])
    d <- sub("^.* is.*from ", "", x)
  } else {
    return(x)
  }
  list(p, op, list(a, b, d))
}

pos <- function(stack, label) {
  id <- which(purrr::map(stack, 1) == label)
  if (!length(id)) {
    stop()
  }
  this <- stack[[id]]
  if (this[[2]] == "between") {
    return((pos(stack, this[[3]][[1]]) + pos(stack, this[[3]][[2]])) / 2)
  } else if (this[[2]] == "at") {
    res <- c(this[[3]][[1]], this[[3]][[2]])
    return(res)
  } else if (this[[2]] == "from") {
    res <- pos(stack, this[[3]][[3]]) + c(this[[3]][[1]], this[[3]][[2]])
    return(res)
  }
}

parse_rules <- function(x) {
  x <- unique(trimws(x[nzchar(trimws(x))]))
  re_b <- "^(\\w+) is between (\\w+) and (\\w+)$"
  re_f <- "^(\\w+) is ([+-]?\\d+),([+-]?\\d+) from (\\w+)$"
  re_a <- "^(\\w+) is at (-?\\d+),(-?\\d+)$"
  lapply(x, function(l) {
    m <- regmatches(l, regexec(re_b, l))[[1]]
    if (length(m)) {
      return(list(co = setNames(c(2, -1, -1), m[2:4]), rhs = c(0, 0)))
    }
    m <- regmatches(l, regexec(re_f, l))[[1]]
    if (length(m)) {
      return(list(
        co = setNames(c(1, -1), m[c(2, 5)]),
        rhs = as.numeric(m[3:4])
      ))
    }
    m <- regmatches(l, regexec(re_a, l))[[1]]
    if (length(m)) {
      return(list(co = setNames(1, m[2]), rhs = as.numeric(m[3:4])))
    }
    stop("unparsed: ", l)
  })
}

build_system <- function(eqs) {
  nm <- unique(unlist(lapply(eqs, function(e) names(e$co))))
  A <- matrix(0, length(eqs), length(nm), dimnames = list(NULL, nm))
  B <- matrix(0, length(eqs), 2, dimnames = list(NULL, c("x", "y")))
  for (i in seq_along(eqs)) {
    for (k in seq_along(eqs[[i]]$co)) {
      j <- names(eqs[[i]]$co)[k]
      A[i, j] <- A[i, j] + eqs[[i]]$co[[k]]
    }
    B[i, ] <- eqs[[i]]$rhs
  }
  list(A = A, B = B)
}

solve_all <- function(x) {
  sys <- build_system(parse_rules(x))
  N <- pracma::nullspace(sys$A)
  sol <- MASS::ginv(sys$A) %*% sys$B
  rownames(sol) <- colnames(sys$A)
  sol
}

#' @rdname day07
#' @export
f07b <- function(x) {
  res <- solve_all(x)
  unname(res["X", ])
}

f07_helper <- function(x) {}


#' @param example Which example data to use (by position or name). Defaults to
#'   1.
#' @rdname day07
#' @export
example_data_07 <- function(example = 1) {
  l <- list(
    a = c()
  )
  l[[example]]
}
