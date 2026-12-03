#' Day 03: Foggy Forest
#'
#' [Foggy Forest](https://adventofcode.com/2026/day/3)
#'
#' @name day03
#' @rdname day03
#' @details
#'
#' **Part One**
#'
#' The train comes to a stop in a large, misty forest. The Elves are here
#' for *petrichor*, and they need the highest quality petrichor possible.
#' The best petrichor comes from natural forests, but the Elves are having
#' trouble remembering whether this part of the forest is
#' [natural](https://en.wikipedia.org/wiki/Old-growth_forest){target="_blank"}
#' or
#' [artificial](https://en.wikipedia.org/wiki/Tree_plantation){target="_blank"}.
#'
#' The local
#' [afforestation](https://en.wikipedia.org/wiki/Afforestation){target="_blank"}
#' protocols call for trees in artificial forests to be somewhat evenly
#' spaced, causing them to sometimes appear in predictable arrangements.
#' Even if the forest has been left unattended for a while, these
#' predictable arrangements can sometimes still be detected.
#'
#' That\'s where you come in. The Elves hand you a map of all of the trees
#' in the area (your puzzle input).
#'
#' The map is a grid where each position either contains a tree (`#`) or
#' just ground (`.`). Your job is to count the number of times that four
#' trees occur exactly at the four corners of a grid-aligned
#' [square](https://en.wikipedia.org/wiki/Square){target="_blank"}.
#'
#' For example, each of these small maps contains one square:
#'
#'     #...#
#'     .....
#'     .....
#'     .....
#'     #...#
#'
#'     .#..#
#'     .....
#'     .....
#'     .#..#
#'     .....
#'
#'     .....
#'     .....
#'     .##..
#'     .##..
#'     .....
#'
#'     #.###
#'     .##.#
#'     ##.##
#'     .#.#.
#'     .##.#
#'
#' These maps each contain two squares:
#'
#'     #..#
#'     .##.
#'     .##.
#'     #..#
#'
#'     #...#
#'     .....
#'     ..#.#
#'     .....
#'     #.#.#
#'
#'     #...#..
#'     .......
#'     ..#...#
#'     .......
#'     #...#..
#'     .......
#'     ..#...#
#'
#'     .##..
#'     .##.#
#'     .....
#'     #.##.
#'     ..##.
#'
#' This map contains *`5`* squares (four small and one large):
#'
#'     #.#.#
#'     .....
#'     #.#.#
#'     .....
#'     #.#.#
#'
#' This map contains *`30`* squares:
#'
#'     #####
#'     #####
#'     #####
#'     #####
#'     #####
#'
#' Analyze your map of all the trees in the area. *How many squares does
#' the map contain?*
#'
#' **Part Two**
#' As you\'re finishing your analysis, one of the Elves points out that the
#' local afforestation protocols don\'t actually require that the trees be
#' planted in a grid-aligned way. The resulting squares might be *rotated*!
#'
#' Your job is once again to count squares, but now, you\'ll need to
#' include squares at any rotation. For example, these maps each contain
#' one square:
#'
#'     #...#
#'     .....
#'     .....
#'     .....
#'     #...#
#'
#'     .#...
#'     ....#
#'     .....
#'     #....
#'     ...#.
#'
#'     ..#..
#'     .....
#'     #...#
#'     .....
#'     ..#..
#'
#'     ....#..
#'     .......
#'     #......
#'     .......
#'     ......#
#'     .......
#'     ..#....
#'
#' These maps each contain *`6`* squares (four small squares, a
#' [medium]{title="What do you call a psychic Dwarf who has escaped from prison? A small medium at large!"}
#' square, and a large square):
#'
#'     #..#..#
#'     .......
#'     .......
#'     #..#..#
#'     .......
#'     .......
#'     #..#..#
#'
#'     ..#....
#'     ....#..
#'     .#....#
#'     ...#...
#'     #....#.
#'     ..#....
#'     ....#..
#'
#' This map contains *`5`* squares:
#'
#'     #.###
#'     .##.#
#'     ##.##
#'     .#.#.
#'     .##.#
#'
#' This map contains *`196`* squares:
#'
#'     #######
#'     #######
#'     #######
#'     #######
#'     #######
#'     #######
#'     #######
#'
#' Analyze your map again. Allowing for rotated squares, *how many squares
#' does the map contain?*
#'
#' @param x some data
#' @return For Part One, `f03a(x)` returns .... For Part Two,
#'   `f03b(x)` returns ....
#' @export
#' @examples
#' f03a(example_data_03())
#' f03b()
f03a <- function(x) {
  r <- nchar(x[1])
  forest <- matrix(unlist(strsplit(x, "")), nrow = r, ncol = r, byrow = TRUE)
  cnt <- 0
  for (l in 1:(r - 1)) {
    for (i in 1:(r - l)) {
      for (j in 1:(r - l)) {
        cnt <- cnt +
          all(
            c(
              forest[i, j],
              forest[i, j + l],
              forest[i + l, j + l],
              forest[i + l, j]
            ) ==
              "#"
          )
      }
    }
  }
  cnt
}


#' @rdname day03
#' @export
f03b <- function(x) {
  r <- nchar(x[1])
  forest <- matrix(unlist(strsplit(x, "")), nrow = r, ncol = r, byrow = TRUE)
  cnt <- 0
  for (l in 1:(r - 1)) {
    for (k in 0:(l - 1)) {
      for (i in 1:(r - l)) {
        for (j in 1:(r - l)) {
          cnt <- cnt +
            all(
              c(
                forest[i, j + k],
                forest[i + k, j + l],
                forest[i + l, j + l - k],
                forest[i + l - k, j]
              ) ==
                "#"
            )
        }
      }
    }
  }
  cnt
}


f03_helper <- function(x) {}


#' @param example Which example data to use (by position or name). Defaults to
#'   1.
#' @rdname day03
#' @export
example_data_03 <- function(example = 1) {
  l <- list(
    a = c()
  )
  l[[example]]
}
