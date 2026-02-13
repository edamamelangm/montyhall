#' Create a new Monty Hall game
#'
#' Randomly assigns one car and two goats behind three doors.
#'
#' @return A character vector of length 3 containing one "car" and two "goat".
#' @export
create_game <- function() {
  sample(c("goat","goat","car"), size = 3, replace = FALSE)
}

#' Select a door
#'
#' Randomly selects one of the three available doors.
#'
#' @return An integer between 1 and 3 representing the chosen door.
#' @export
select_door <- function() {
  sample(1:3, 1)
}

#' Open a goat door
#'
#' Given the game configuration and the contestant's initial choice,
#' the host opens one door containing a goat that is not the
#' contestant's selected door.
#'
#' @param game A character vector representing door contents.
#' @param a.pick An integer representing the contestant's chosen door.
#'
#' @return An integer representing the door opened by the host.
#' @export
open_goat_door <- function(game, a.pick) {

  eligible <- which(game == "goat" & seq_along(game) != a.pick)

  if (length(eligible) == 1) {
    return(eligible)
  }

  sample(eligible, 1)
}

#' Determine the final door choice
#'
#' Returns the contestant's final door choice based on whether
#' they choose to stay with their original selection or switch.
#'
#' @param stay Logical value. If TRUE, the contestant stays with
#'   the original pick. If FALSE, the contestant switches.
#' @param opened.door An integer representing the door opened by the host.
#' @param a.pick An integer representing the contestant's original pick.
#'
#' @return An integer representing the contestant's final door choice.
#' @export
change_door <- function(stay = TRUE, opened.door, a.pick) {
  if (stay) return(a.pick)

  remaining <- setdiff(1:3, c(a.pick, opened.door))
  remaining[1]  # ensures length 1
}

#' Determine game outcome
#'
#' Determines whether the contestant's final door selection
#' results in winning the car.
#'
#' @param final.pick An integer representing the final door choice.
#' @param game A character vector representing door contents.
#'
#' @return A character string equal to "WIN" or "LOSE".
#' @export
determine_winner <- function(final.pick, game) {
  if (game[final.pick] == "car") "WIN" else "LOSE"
}

#' Play one Monty Hall simulation
#'
#' Runs a single simulation of the Monty Hall game and
#' compares the outcomes of staying versus switching.
#'
#' @return A data frame with two rows containing the strategy
#'   ("stay" or "switch") and the corresponding outcome.
#' @export
play_game <- function() {

  new.game    <- create_game()
  first.pick  <- select_door()
  opened.door <- open_goat_door(new.game, first.pick)

  final.stay   <- change_door(stay=TRUE,  opened.door=opened.door, a.pick=first.pick)
  final.switch <- change_door(stay=FALSE, opened.door=opened.door, a.pick=first.pick)

  outcome.stay   <- determine_winner(final.stay,   new.game)
  outcome.switch <- determine_winner(final.switch, new.game)

  data.frame(
    strategy = c("stay", "switch"),
    outcome  = c(outcome.stay, outcome.switch),
    stringsAsFactors = FALSE
  )
}