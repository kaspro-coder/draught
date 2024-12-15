package apps.app120

import cs214.webapp.*
import cs214.webapp.server.ClockDrivenStateMachine
import scala.util.{Try, Success, Failure}

/**
 * Class handling the logic for the Draught Game.
 * Extends `ClockDrivenStateMachine` to manage events, state transitions, and projections.
 */

class Logic extends ClockDrivenStateMachine[Event, State, View]:



  /** App information for identification purposes */

  override val appInfo: AppInfo = AppInfo(
    id = "app120",
    name = "Draught Game",
    description = "A classic draught game with promotion to kings.",
    year = 2024
  )

    /** The clock period in milliseconds */
  override val clockPeriodMs: Int = 1000

    /** The wire format used for events and views */
  override val clockDrivenWire: AppWire[Event, View] = Wire

  /**
   * Initializes the game state.
   * 
   * @param clients A sequence of user IDs for the two players.
   * @return The initial state of the game.
   */
  override def init(clients: Seq[UserId]): State =
    val board = Vector.tabulate(8, 8) { (row, col) =>
      if (row < 3 && (row + col) % 2 == 1) Some(Piece(PieceType.Man, clients.head))
      else if (row > 4 && (row + col) % 2 == 1) Some(Piece(PieceType.Man, clients.last))
      else None
    }
    State(
      board = board,
      currentPlayer = clients.head,
      capturedPieces = clients.map(_ -> 0).toMap,
      possibleMoves = Vector.empty,
      phase = GamePhase.PieceSelection,
      players = clients.take(2),
      timers = clients.take(2).map(_ -> 600000L).toMap
    )

  /**
   * Handles state transitions based on events.
   * 
   * @param state The current state of the game.
   * @param userId The user ID of the player initiating the event.
   * @param event The event to process (either a tick or a game event).
   * @return A sequence of actions resulting from the transition.
   */
  override def transition(state: State)(
      userId: UserId,
      event: Either[Tick, Event]
  ): Try[Seq[Action[State]]] = Try {
  
    event match
      case Left(Tick(_))  =>
        val defaultTimer: Long = 0L
        val player = state.currentPlayer
        val timer: Long = state.timers.getOrElse(player, defaultTimer)
        val otherPlayer = state.players.find(_ != player).getOrElse(throw new IllegalStateException("No other player found"))
        if timer - clockPeriodMs <= 0 then
          Seq(
            Action.Render(state.copy(phase = GamePhase.Finished(otherPlayer)))           )
        else
          val newTimerValue = timer - clockPeriodMs
          Seq(Action.Render(state.copy(
            timers = state.timers.updated(state.currentPlayer, newTimerValue)
          )))
      case _ if(!anyPossibleMove(state)) =>
        val otherPlayer = state.players.find(_ != state.currentPlayer).getOrElse(throw new IllegalStateException("No other player found"))
        Seq(
          Action.Render(state.copy(phase = GamePhase.Finished(otherPlayer))),
          
        )
      case Right(Event.SelectPiece(position)) =>
        if state.currentPlayer != userId then
          throw IllegalMoveException("It's not your turn!")
        state.board.lift(position.row).flatMap(_.lift(position.col)) match
          case Some(Some(piece)) if piece.owner == userId =>
            val newPossibleMoves = getPossibleMoves(state, position, false)
            val newState = state.copy(possibleMoves = newPossibleMoves, phase = GamePhase.MoveSelection)
            Seq(Action.Render(newState))
          case _ => throw IllegalMoveException("Invalid piece selection.")

      case Right(Event.MovePiece(from, to)) =>
        if state.currentPlayer != userId then
          throw IllegalMoveException("It's not your turn!")
        if state.phase != GamePhase.MoveSelection then
          throw IllegalMoveException("Please choose a piece.")
        applyMove(state, from, to).map { newState =>
          Seq(Action.Render(newState))
        }.getOrElse {
          throw IllegalMoveException("Invalid move.")
        }
      case Right(Event.RestartGame) =>
        Seq(Action.Render(init(state.players)))
      case Right(Event.Surrender) =>
        val otherPlayer = state.players.find(_ != userId).getOrElse(throw new IllegalStateException("No other player found"))
        Seq(Action.Render(state.copy(phase = GamePhase.Finished(otherPlayer))))
      case _ => Seq()
  }

  /**
   * Projects the current game state into a view specific to the given user.
   * 
   * @param state The current state of the game.
   * @param userId The user ID of the player requesting the view.
   * @return A view of the game tailored for the player.
   */
  override def project(state: State)(userId: UserId): View = {

    val boardView = state.board.map(_.map {
      case Some(piece) =>
        Some(Piece(
          pieceType = piece.pieceType,
          owner =  piece.owner
        ))
      case None => None
    })
    val winnerView: Option[String] = state.phase match
      case GamePhase.Finished(winnerOption) => Some(winnerOption)
      case _ => None


    val adjustedBoardView =
      if (state.currentPlayer == userId) boardView.reverse
      else boardView

    View(
      board = boardView,
      currentPlayer = state.currentPlayer, 
      possibleMoves = state.possibleMoves,
      players = state.players,
      capturedPieces = state.capturedPieces,
      timers = state.timers,
      winner = winnerView
    )
  }
  /**
   * Checks if any piece of the current player can perform a capture.
   * 
   * @param state The current state of the game.
   * @return True if any capture is possible, false otherwise.
   */
  def hasAnyCapture(state: State): Boolean = {
    val board = state.board
    val currentPlayer = state.currentPlayer

    board.zipWithIndex.exists { case (row, rowIndex) =>
      row.zipWithIndex.exists { case (cell, colIndex) =>
        cell.exists { piece =>
          piece.owner == currentPlayer &&
          calculatePossibleMoves(state, Position(rowIndex, colIndex), hasMoved = false).exists { target =>
            val dr = (target.row - rowIndex).sign
            val dc = (target.col - colIndex).sign
            val intermediate = Position(rowIndex + dr, colIndex + dc)
            board(intermediate.row)(intermediate.col).exists(_.owner != currentPlayer)
          }
        }
      }
    }
  }
  
  /**
   * Checks if any move is possible for the current player.
   * 
   * @param state The current state of the game.
   * @return True if at least one move is possible, false otherwise.
   */
  def anyPossibleMove(state: State): Boolean = 
    val board = state.board
    val currentPlayer = state.currentPlayer
    board.zipWithIndex.exists { case (row, rowIndex) =>
      row.zipWithIndex.exists { case (cell, colIndex) =>
        cell.exists { piece =>
          piece.owner == currentPlayer &&
          calculatePossibleMoves(state, Position(rowIndex, colIndex), hasMoved = false).nonEmpty
        }
      }
    }

  /**
   * Calculates the possible moves for a piece at a specific position.
   * 
   * @param state The current state of the game.
   * @param position The position of the piece.
   * @param hasMoved Indicates if the piece has already moved this turn.
   * @return A vector of all possible moves.
   */  
  def getPossibleMoves(state: State, position: Position, hasMoved: Boolean): Vector[Position] = {
    val board = state.board
    val currentPlayer = state.currentPlayer

    val globalCapturesAvailable = hasAnyCapture(state)

    val possibleMoves = calculatePossibleMoves(state, position, hasMoved)

    if (globalCapturesAvailable) {
      possibleMoves.filter { target =>
        val from = position
        val dr = (target.row - from.row).sign
        val dc = (target.col - from.col).sign
        val intermediate = Position(from.row + dr, from.col + dc)

        board(intermediate.row)(intermediate.col).exists(_.owner != currentPlayer)
      }
    } else {
      possibleMoves
    }
  }

  /**
   * Calculates all possible moves for a piece.
   * 
   * @param state The current state of the game.
   * @param position The position of the piece to analyze.
   * @param hasMoved Indicates if the piece has already moved.
   * @return A vector of all possible moves.
   */
  def calculatePossibleMoves(state: State, position: Position, hasMoved: Boolean): Vector[Position] = 
    val board = state.board
    val size = board.length
    val currentPlayer = state.currentPlayer

    /**
     * Checks if a position is within the bounds of the board.
     *
     * @param pos The position to check.
     * @return True if the position is within the board's dimensions, false otherwise.
     */
    def isWithinBounds(pos: Position): Boolean =
      pos.row >= 0 && pos.row < size && pos.col >= 0 && pos.col < size

    /**
     * Checks if a position on the board is empty.
     *
     * @param pos The position to check.
     * @return True if the position is within bounds and unoccupied, false otherwise.
     */  
    def isEmpty(pos: Position): Boolean =
      isWithinBounds(pos) && board(pos.row)(pos.col).isEmpty

    /**
     * Checks if a position contains an enemy piece.
     *
     * @param pos The position to check.
     * @param owner The current player's ID.
     * @return True if the position contains a piece owned by the opponent, false otherwise.
     */
    def isEnemyPiece(pos: Position, owner: UserId): Boolean =
      isWithinBounds(pos) && board(pos.row)(pos.col).exists(_.owner != owner)

    /**
     * Generates all possible moves for a standard piece (man).
     *
     * @param piece The piece to evaluate.
     * @param from The position of the piece on the board.
     * @return A vector of all valid positions the piece can move to, including captures.
     */
    def manMoves(piece: Piece, from: Position): Vector[Position] = {
      val forwardDirections =
        if (piece.owner == state.players.head) Vector((1, -1), (1, 1)) 
        else if (piece.owner == state.players.last) Vector((-1, -1), (-1, 1)) 
        else Vector.empty

      val allDirections = Vector((1, -1), (1, 1), (-1, -1), (-1, 1)) 

      val simpleMoves = forwardDirections.flatMap { case (dr, dc) =>
        val target = Position(from.row + dr, from.col + dc)
        if (isEmpty(target) && !hasMoved) Vector(target) else Vector.empty
      }

      val captureMoves = allDirections.flatMap { case (dr, dc) =>
        val target = Position(from.row + dr, from.col + dc)
        val jump = Position(from.row + 2 * dr, from.col + 2 * dc)

        if (isEnemyPiece(target, piece.owner) && isEmpty(jump)) Vector(jump) else Vector.empty
      }

      simpleMoves ++ captureMoves
    }
    /**
     * Generates all possible moves for a king piece.
     *
     * @param piece The king piece to evaluate.
     * @param from The position of the king on the board.
     * @return A vector of all valid positions the king can move to, including captures.
     */
    def kingMoves(piece: Piece, from: Position): Vector[Position] = {
      val directions = Vector((-1, -1), (-1, 1), (1, -1), (1, 1))

      directions.flatMap { case (dr, dc) =>
        LazyList
          .from(1)
          .map(i => Position(from.row + i * dr, from.col + i * dc)) 
          .takeWhile(isWithinBounds) 
          .span(pos => isEmpty(pos)) match { 
            case (emptyPositions, remainingPositions) =>
              val captures = remainingPositions.headOption match {
                case Some(enemyPos) if isEnemyPiece(enemyPos, piece.owner) =>
                  val jumpPos = Position(enemyPos.row + dr, enemyPos.col + dc)
                  if (isEmpty(jumpPos)) Vector(jumpPos) else Vector.empty 
                case _ => Vector.empty 
              }
              emptyPositions ++ captures 
          }
      }
    }

      board(position.row)(position.col) match 
        case Some(piece) =>
          piece.pieceType match 
            case PieceType.Man => manMoves(piece, position) 
            case PieceType.King => kingMoves(piece, position)
        case None => Vector.empty
        


  /**
   * Applies a move to the game state.
   * 
   * @param state The current state of the game.
   * @param from The initial position of the piece.
   * @param to The destination position of the piece.
   * @return The new state of the game after the move is applied.
   */
  def applyMove(state: State, from: Position, to: Position): Try[State] = Try {
    val board = state.board
    val piece = board(from.row)(from.col).getOrElse(
      throw new IllegalArgumentException("No piece at the source position.")
    )

    def isValidMove(state: State, from: Position, to: Position): Boolean = 
      val piece = state.board(from.row)(from.col)
      piece.exists { p =>
        val possibleMoves = calculatePossibleMoves(state, from, hasMoved = false)
        possibleMoves.contains(to)
      }
    /**
     * Determines the positions of all pieces captured during a move.
     *
     * @param from The starting position of the piece.
     * @param to The ending position of the piece.
     * @return A vector of positions representing the captured pieces.
     */
    def capturedPiecesPositions(from: Position, to: Position): Vector[Position] = 
      val dr = (to.row - from.row).sign
      val dc = (to.col - from.col).sign
      val steps = (to.row - from.row).abs - 1

      (1 to steps).map(i => Position(from.row + i * dr, from.col + i * dc)).toVector
        .filter(pos => state.board(pos.row)(pos.col).isDefined)

    if (!isValidMove(state, from, to)) throw new IllegalArgumentException("Invalid move.")

    val clearedBoard = board.updated(from.row, board(from.row).updated(from.col, None))

    val capturedPositions = capturedPiecesPositions(from, to)
    val boardAfterCapture = capturedPositions.foldLeft(clearedBoard) { (updatedBoard, pos) =>
      updatedBoard.updated(pos.row, updatedBoard(pos.row).updated(pos.col, None))
    }

    val capturesCount = capturedPositions.size
    val updatedCapturedPieces = state.capturedPieces.updated(
      state.currentPlayer,
      state.capturedPieces(state.currentPlayer) + capturesCount
    )

    val promotedPiece =
      if (piece.pieceType == PieceType.Man && (to.row == 0 || to.row == board.size - 1)) {
        piece.copy(pieceType = PieceType.King)
      } else {
        piece
      }

    val updatedBoard = boardAfterCapture.updated(to.row, boardAfterCapture(to.row).updated(to.col, Some(promotedPiece)))

    val hasCaptured = capturesCount > 0

    val newPossibleMoves =
      if (hasCaptured) calculatePossibleMoves(
        state.copy(board = updatedBoard),
        to,
        hasMoved = true
      ).filter { target =>
        val dr = (target.row - to.row).sign
        val dc = (target.col - to.col).sign
        val intermediate = Position(to.row + dr, to.col + dc)
        updatedBoard(intermediate.row)(intermediate.col).exists(_.owner != state.currentPlayer)
      } else Vector.empty

    if (newPossibleMoves.nonEmpty) {
      state.copy(
        board = updatedBoard,
        currentPlayer = state.currentPlayer,
        capturedPieces = updatedCapturedPieces,
        possibleMoves = newPossibleMoves,
        phase = GamePhase.MoveSelection 
      )
    } else {
      val nextPlayer = state.capturedPieces.keys.find(_ != state.currentPlayer).getOrElse(state.currentPlayer)
      state.copy(
        board = updatedBoard,
        currentPlayer = nextPlayer,
        capturedPieces = updatedCapturedPieces,
        possibleMoves = Vector.empty,
        phase = GamePhase.PieceSelection
      )
    }
  }





