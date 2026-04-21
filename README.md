# Tic Tac Toe Game in R
tic_tac_toe <- function() {
  # Initialize the board
  board <- matrix(" ", 3, 3)
  current_player <- "X"
  
  cat("Welcome to Tic Tac Toe!\n")
  cat("Enter row (1-3) and column (1-3) separated by space\n")
  cat("Positions:\n")
  cat(" 1 | 2 | 3 \n")
  cat("-----------\n")
  cat(" 4 | 5 | 6 \n")
  cat("-----------\n")
  cat(" 7 | 8 | 9 \n\n")
  
  # Function to print the board
  print_board <- function(board) {
    cat("\nCurrent Board:\n")
    for (i in 1:3) {
      cat(" ", board[i,1], " | ", board[i,2], " | ", board[i,3], "\n")
      if (i < 3) cat("-----------\n")
    }
    cat("\n")
  }
  
  # Function to check for winner
  check_winner <- function(board, player) {
    # Check rows
    for (i in 1:3) {
      if (all(board[i,] == player)) return(TRUE)
    }
    # Check columns
    for (j in 1:3) {
      if (all(board[,j] == player)) return(TRUE)
    }
    # Check diagonals
    if (board[1,1] == player && board[2,2] == player && board[3,3] == player) return(TRUE)
    if (board[1,3] == player && board[2,2] == player && board[3,1] == player) return(TRUE)
    return(FALSE)
  }
  
  # Function to check if board is full
  is_board_full <- function(board) {
    return(!any(board == " "))
  }
  
  # Main game loop
  while (TRUE) {
    print_board(board)
    
    # Get player move
    repeat {
      move <- tryCatch({
        input <- readline(paste("Player", current_player, "move (row col): "))
        if (input == "") stop("No input")
        nums <- as.numeric(strsplit(trimws(input), " ")[[1]])
        if (length(nums) != 2 || any(is.na(nums)) || 
            any(nums < 1) || any(nums > 3)) {
          stop("Invalid input")
        }
        nums
      }, error = function(e) NULL)
      
      if (!is.null(move)) break
      cat("Invalid input! Please enter row (1-3) and column (1-3) separated by space.\n")
    }
    
    row <- move[1]
    col <- move[2]
    
    # Check if position is valid
    if (board[row, col] != " ") {
      cat("Position already taken! Try again.\n")
      next
    }
    
    # Place move
    board[row, col] <- current_player
    
    # Check for winner
    if (check_winner(board, current_player)) {
      print_board(board)
      cat("Player", current_player, "WINS! 🎉\n")
      break
    }
    
    # Check for draw
    if (is_board_full(board)) {
      print_board(board)
      cat("It's a DRAW! 🤝\n")
      break
    }
    
    # Switch player
    current_player <- ifelse(current_player == "X", "O", "X")
  }
  
  # Ask to play again
  play_again <- readline("Play again? (y/n): ")
  if (tolower(substr(play_again, 1, 1)) == "y") {
    tic_tac_toe()
  } else {
    cat("Thanks for playing! 👋\n")
  }
}

# Start the game
tic_tac_toe()
