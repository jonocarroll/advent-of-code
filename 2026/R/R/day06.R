#' Day 06: Obscured Airfield
#'
#' [Obscured Airfield](https://adventofcode.com/2026/day/6)
#'
#' @name day06
#' @rdname day06
#' @details
#'
#' **Part One**
#'
#' Visibility from the storms is so bad that you don\'t even notice the
#' towering [control
#' tower](https://en.wikipedia.org/wiki/Air_traffic_control#Airport_traffic_control_tower){target="_blank"}
#' until you\'re almost right next to it. Although there haven\'t been any
#' planes in or out recently, an entire delivery of *pixie dust* is still
#' here from one of the last planes that made it in. Since it\'s not a very
#' safe substance to handle, the Elves shoo you away while they transfer it
#' to the train.
#'
#' Because no planes are flying, the airfield staff are taking this
#' opportunity to install a completely new airfield lighting system. The
#' lighting system is a *large, square grid of lights*; each light is
#' connected to the orthogonally ([not
#' diagonally]{title="Yep, still dishonorable."}) adjacent lights by
#' *wires*.
#'
#' There\'s just one problem: the lighting system is currently *all tangled
#' up*, and the Elves are having trouble untangling it. Fortunately, it
#' comes with an *instruction manual* (your puzzle input) which describes
#' *which lights are connected* to which other lights.
#'
#' For example, suppose you had the following instruction manual:
#'
#'     7-8
#'     6-9,8
#'     1-4,6
#'     5-7,6,2
#'     9-2,4
#'     3-1
#'     8-3
#'
#' Each line of text contains the ID of a light, a dash, and then a
#' comma-separated list of other light IDs that the first light is
#' connected to. So, the line `7-8` means \"light `7` is connected to light
#' `8`\", while the line `5-7,6,2` means \"light `5` is connected to light
#' `7`, light `6`, and light `2`\" (but says nothing about whether lights
#' `7`, `6`, or `2` are connected with each other). Connections aren\'t
#' directional; `1-2` means the same thing as `2-1`.
#'
#' Visually, the above example unfolds into the following shape:
#'
#'     4--9--2
#'     |  |  |
#'     1--6--5
#'     |  |  |
#'     3--8--7
#'
#' To begin, the Elves would like to know the ID of the light which is
#' *exactly in the middle of the grid*. In the above example, the ID of the
#' light in the middle of the grid is *`6`*.
#'
#' Analyze the wire connections described in the instruction manual. *What
#' is the ID of the light which is exactly in the middle of the grid?*
#'
#' **Part Two**
#' Based on your analysis, the Elves start to untangle the giant grid of
#' lights and wires. Directly connected lights are all the same distance
#' apart, and the wires neatly form squares with lights at the corners.
#' However, they quickly realize a new problem: they don\'t know the
#' correct orientation for the grid!
#'
#' Fortunately, the lighting system also comes with a method that can be
#' used to set up the grid in exactly the correct orientation by putting
#' the lights with IDs `1`, `2`, and `3` at specific
#' [coordinates](https://en.wikipedia.org/wiki/Cartesian_coordinate_system){target="_blank"}:
#'
#' - The light with ID `1` goes at coordinates `47,30`.
#' - The light with ID `2` goes at coordinates `29,59`.
#' - The light with ID `3` goes at coordinates `56,35`.
#'
#' After flipping and rotating the grid appropriately to line up those
#' lights at the necessary positions, the lighting system is correctly
#' oriented.
#'
#' In the above example, if you were to instead place the light with ID `1`
#' at `11,20`, place the light with ID `2` at `10,22`, and place the light
#' with ID `3` at `12,20`, then the light with ID `7` would end up at
#' coordinates *`12,22`*. (This example uses much smaller coordinates for
#' light IDs `1`, `2`, and `3` because it unfolds into a much smaller shape
#' than your actual input. Your actual input should use the three
#' coordinates in the list above.)
#'
#' Once the lighting system is correctly positioned, *what are the
#' coordinates of the light with ID `2026`?*
#'
#' @param x some data
#' @return For Part One, `f06a(x)` returns .... For Part Two,
#'   `f06b(x)` returns ....
#' @export
#' @examples
#' f06a(example_data_06())
#' f06b()
f06a <- function(x) {
  cons <- strsplit(x, "-")
  e <- purrr::map_df(cons, \(x) {
    data.frame(a = x[1], b = strsplit(x[2], ",")[[1]])
  })
  g <- igraph::graph_from_data_frame(e, directed = FALSE)
  igraph::graph_center(g)
}


#' @rdname day06
#' @export
f06b <- function(x) {
  cons <- strsplit(x, "-")
  e <- purrr::map_df(cons, \(x) {
    data.frame(a = x[1], b = strsplit(x[2], ",")[[1]])
  })
  g <- igraph::graph_from_data_frame(e, directed = FALSE)

  fixed <- rbind(c(47, 30), c(29, 59), c(56, 35))
  # fixed <- rbind(c(11, 20), c(10, 22), c(12, 20))
  idx <- match(c("1", "2", "3"), igraph::V(g)$name)

  l0 <- igraph::layout_with_kk(g)

  # Affine map T: [x y 1] %*% T = target
  affine <- solve(cbind(l0[idx, ], 1), fixed)
  l <- round(cbind(l0, 1) %*% affine)

  # l[which(names(V(g)) == "7"), ]
  paste(l[which(names(igraph::V(g)) == "2026"), ], collapse = ",")
}


f06_helper <- function(x) {}


#' @param example Which example data to use (by position or name). Defaults to
#'   1.
#' @rdname day06
#' @export
example_data_06 <- function(example = 1) {
  l <- list(
    a = c()
  )
  l[[example]]
}
