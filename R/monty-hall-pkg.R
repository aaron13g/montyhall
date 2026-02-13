#' @title
#'   Create a new Monty Hall Problem game.
#'
#' @description
#'   `create_game()` generates a new game that consists of two doors
#'   with goats behind them, and one with a car.
#'
#' @details
#'   The game setup replicates the game on the TV show "Let's
#'   Make a Deal" where there are three doors for a contestant
#'   to choose from, one of which has a car behind it and two
#'   have goats. The contestant selects a door, then the host
#'   opens a door to reveal a goat, and then the contestant is
#'   given an opportunity to stay with their original selection
#'   or switch to the other unopened door. There was a famous
#'   debate about whether it was optimal to stay or switch when
#'   given the option to switch, so this simulation was created
#'   to test both strategies.
#'
#' @param ... no arguments are used by the function.
#'
#' @return The function returns a length 3 character vector
#'   indicating the positions of goats and the car.
#'
#' @examples
#'   create_game()
#'
#' @export
create_game <- function()
{
    a.game <- sample( x=c("goat","goat","car"), size=3, replace=F )
    return( a.game )
}



#' @title
#'   Selects the user's door for the Monty Hall Game
#'
#' @description
#'   `select_door()` selects the user's door from the available
#'   doors
#'
#' @details
#'   The door selection uses a random sample from choices 1 to 3
#'   This returns a number between 1 and 3 which serves as the user's
#'   first pick for this game.
#'
#' @param ... no arguments are used by the function.
#'
#' @return The function returns an integer whose value is 1,2, or 3
#'   indicating the positions of the selected door
#'
#' @examples
#'   select_door()
#' @export
select_door <- function( )
{
  doors <- c(1,2,3)
  a.pick <- sample( doors, size=1 )
  return( a.pick )  # number between 1 and 3
}



#' @title
#'   Host opens a goat door given the game and contestant pick.
#'
#' @description
#'   `open_goat_door()` opens one of the two goat doors
#'
#' @details
#'   This function takes the game vector which is a character vector
#'   created by the create_game() function, and an integer from 1-3.
#'   Using this, IF a.pick corresponds with the position of a car
#'   in the game vector, then the host randomly ipens one of the two goat doors
#'   IF a.pick corresponds with a goat door, then this function, the host,
#'   opens the only remaining goat door NOT a.pick or the position which is car
#'
#' @param game Character vector length 3 from create_game()
#' @param a.pick Integer door index (1-3) from select_door()
#'
#' @return scalar door index (1–3) representing the opened door (goat)
#'
#' @examples
#'   game <- create_game()
#'   pick <- select_door()
#'   open_goat_door(game, pick)
#'
#' @export
open_goat_door <- function( game, a.pick )
{
   doors <- c(1,2,3)
   # if contestant selected car,
   # randomly select one of two goats
   if( game[ a.pick ] == "car" )
   {
     goat.doors <- doors[ game != "car" ]
     opened.door <- sample( goat.doors, size=1 )
   }
   if( game[ a.pick ] == "goat" )
   {
     opened.door <- doors[ game != "car" & doors != a.pick ]
   }
   return( opened.door ) # number between 1 and 3
}



#' @title
#'   Option to change doors after the host has revealed one.
#'
#' @description
#'   `change_door` returns door based on if contestant stays or switched
#'
#' @details
#'   This function takes a boolean (T/F) to decide if the contestant
#'   wants to stay (if stay=T), or switch to a different door (stay=F).
#'   If stay=T, the function returns a.pick, the door selected from
#'   select_door(), as the final.pick. If stay=F, final.pcik becomes the only
#'   door which has not been opened (ie. not opened.door and not a.pick).
#'
#' @param stay logical, the decision to stay=T or switch (stay=F)
#' @param opened.door scalar door index opened by host from open_goat_door()
#' @param a.pick scalar door index (1–3) from select_door(), the original pick
#'
#' @return scalar door index (1–3) representing the final pick
#'
#' @examples
#'   game <- create_game()
#'   pick <- select_door()
#'   opened <- open_goat_door(game, pick)
#'   change_door(TRUE, opened, pick)
#'
#' @export
change_door <- function( stay=T, opened.door, a.pick )
{
   doors <- c(1,2,3)

   if( stay )
   {
     final.pick <- a.pick
   }
   if( ! stay )
   {
     final.pick <- doors[ doors != opened.door & doors != a.pick ]
   }

   return( final.pick )  # number between 1 and 3
}



#' @title
#'   Determines which door was the car door. The host reveals the winning door
#'
#' @description
#'   `determine_winner` returns WIN if contestant final pick was the car door
#'   and returns LOSE if the final pick was a goat door
#'
#' @details
#'   This function takes the index (between 1 and 3) as the users final pick.
#'   It also takes the game character vector containing the labels for the doors
#'   which has two goats and a car in some order. If the position
#'   of final.pick corresponds with "car" in the game vector, this returns WIN.
#'   If the position of final.pcik corresponds with "goat" in the game vector
#'   this function returns LOSE.
#'
#' @param final.pick scalar door index (1–3).
#' @param game character vector length 3 from create_game()
#'
#' @return Character “WIN” or “LOSE”
#'
#' @examples
#'   game <- create_game()
#'   pick <- select_door()
#'   opened <- open_goat_door(game, pick)
#'
#'   # Stay strategy
#'   final_stay <- change_door(TRUE, opened, pick)
#'   determine_winner(final_stay, game)
#'
#'   # Switch strategy
#'   final_switch <- change_door(FALSE, opened, pick)
#'   determine_winner(final_switch, game)
#'
#' @export
determine_winner <- function( final.pick, game )
{
   if( game[ final.pick ] == "car" )
   {
      return( "WIN" )
   }
   if( game[ final.pick ] == "goat" )
   {
      return( "LOSE" )
   }
}





#' @title
#'   Simulate one Monty Hall game
#' @description
#'   This runs one Monty Hall game using stay and switch strategoes.
#'   It outputs the outcome for both.
#'
#' @details
#'   This function creates a game using the `create_game` function.
#'   It then picks a door using the `select_door` function.
#'   Then the host opens a goat door, revealing the location of one
#'   of the two goats to the players. Then the function computes the final pick
#'   for each outcome, and if this was a win/loss.
#'
#' @param ... no arguments are used by the function.
#' @return Data Frame with two rows and columns; strategy and outcome
#' @examples
#'   play_game()
#' @export
play_game <- function( )
{
  new.game <- create_game()
  first.pick <- select_door()
  opened.door <- open_goat_door( new.game, first.pick )

  final.pick.stay <- change_door( stay=T, opened.door, first.pick )
  final.pick.switch <- change_door( stay=F, opened.door, first.pick )

  outcome.stay <- determine_winner( final.pick.stay, new.game  )
  outcome.switch <- determine_winner( final.pick.switch, new.game )

  strategy <- c("stay","switch")
  outcome <- c(outcome.stay,outcome.switch)
  game.results <- data.frame( strategy, outcome,
                              stringsAsFactors=F )
  return( game.results )
}






#' @title
#'   Simulate multiple Monty Hall Games and their outcomes
#' @description
#'   Repeats `play_game()` "n" times and prints row-wise proportions of
#'  win.
#' @details
#'   This function collects results of the `play_game()` function into a list,
#'   binds them into a dataframe, and prints the results
#'   (stay vs switch win rates).
#' @param n integer number of smulations (defaulted to 100)
#' @return Data Frame with 2n rows (due to two strategies per game)
#' @examples
#'   play_n_games(100)
#' @export
play_n_games <- function( n=100 )
{

  library( dplyr )
  results.list <- list()   # collector
  loop.count <- 1

  for( i in 1:n )  # iterator
  {
    game.outcome <- play_game()
    results.list[[ loop.count ]] <- game.outcome
    loop.count <- loop.count + 1
  }

  results.df <- dplyr::bind_rows( results.list )

  table( results.df ) %>%
  prop.table( margin=1 ) %>%  # row proportions
  round( 2 ) %>%
  print()

  return( results.df )

}
