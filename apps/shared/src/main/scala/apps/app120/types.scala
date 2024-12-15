package apps.app120

import cs214.webapp.UserId


/**
 * Events triggered by players during the game.
 */
enum Event:
  case SelectPiece(position: Position)       //  Event for selecting a piece on the board.
  case MovePiece(from: Position, to: Position) // Event for moving a piece from one position to another.
  case RestartGame                            // Event for restarting the game.
  case Surrender                              // Event for surrendering the game.

/**
 * Represents a position on the board.
 *
 * @param row The row index of the position.
 * @param col The column index of the position.
 */
case class Position(row: Int, col: Int)

// Possible phases of the game.
enum GamePhase:
  case PieceSelection                   // Phase where the player needs to select a piece to move.
  case MoveSelection                    // Phase where the player has selected a piece and must choose a move.
  case Finished(winner: UserId)         // Phase indicating the game has finished.
  

/**
 * Represents the complete state of the game at any point.
 *
 * @param board The game board, represented as a 2D vector of optional pieces (None for empty squares).
 * @param currentPlayer The ID of the player whose turn it is.
 * @param possibleMoves A vector of positions indicating possible moves for the currently selected piece.
 * @param capturedPieces A map of each player's ID to the number of pieces they have captured.
 * @param phase The current phase of the game.
 * @param players A sequence of the two players participating in the game.
 * @param timers A map of each player's ID to their remaining time (in milliseconds).
 */
case class State(
    board: Vector[Vector[Option[Piece]]], 
    currentPlayer: UserId,                
    possibleMoves: Vector[Position],      
    capturedPieces: Map[UserId, Int],    
    phase: GamePhase,                     
    players : Seq[UserId],               
    timers: Map[UserId, Long]             
)

// Represents the different types of pieces in the game.
enum PieceType:
  case Man    // A standard piece (man).
  case King   //  A promoted piece (king).

/**
 * Represents a piece on the board.
 *
 * @param pieceType The type of the piece (man or king).
 * @param owner The user ID of the player who owns this piece.
 */
case class Piece(
    pieceType: PieceType,
    owner: UserId 
)

/**
 * A customized view of the game for a player.
 *
 * @param board The projected state of the board.
 * @param currentPlayer The user ID of the player whose turn it is.
 * @param possibleMoves A vector of positions indicating the possible moves.
 * @param players The list of players in the game.
 * @param capturedPieces A map of each player's ID to the number of pieces they have captured.
 * @param timers A map of each player's ID to their remaining time (in milliseconds).
 * @param winner The ID of the winning player, if the game is finished.
 */
case class View(
    board: Vector[Vector[Option[Piece]]], 
    currentPlayer: UserId,                
    possibleMoves: Vector[Position],     
    players: Seq[UserId],                 
    capturedPieces: Map[UserId, Int],    
    timers: Map[UserId, Long],
    winner: Option[UserId]

)

/**
 * A view of a piece customized for the player.
 *
 * @param pieceType The type of the piece (man or king).
 * @param isYours Indicates if the piece belongs to the current player.
 */
case class PieceView(
    pieceType: PieceType,
    isYours: Boolean // Indique si la pièce appartient au joueur actuel
)