package apps.app120

import cs214.webapp.*
import cs214.webapp.server.ClockDrivenStateMachine
import scala.util.{Try, Success, Failure}

class Logic extends ClockDrivenStateMachine[Event, State, View]:

  override val appInfo: AppInfo = AppInfo(
    id = "app120",
    name = "Draught Game",
    description = "A classic draught game with promotion to kings.",
    year = 2024
  )

  override val clockPeriodMs: Int = 1000

  override val clockDrivenWire: AppWire[Event, View] = Wire

  // Initialisation de l'état du jeu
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

  // Transition (gestion des événements)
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
        val otherPlayer = state.players.find(_ != state.currentPlayer).getOrElse(throw new IllegalStateException("No other player found"))
        Seq(Action.Render(state.copy(phase = GamePhase.Finished(otherPlayer))))
      case _ => Seq()
  }

  override def project(state: State)(userId: UserId): View = {
    // Projection du plateau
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

  def getPossibleMoves(state: State, position: Position, hasMoved: Boolean): Vector[Position] = {
    val board = state.board
    val currentPlayer = state.currentPlayer

    // Vérifiez si des captures sont possibles pour toutes les pièces
    val globalCapturesAvailable = hasAnyCapture(state)

    // Obtenez les mouvements possibles pour la pièce à la position donnée
    val possibleMoves = calculatePossibleMoves(state, position, hasMoved)

    if (globalCapturesAvailable) {
      // Filtrer uniquement les captures pour cette pièce
      possibleMoves.filter { target =>
        val from = position
        val dr = (target.row - from.row).sign
        val dc = (target.col - from.col).sign
        val intermediate = Position(from.row + dr, from.col + dc)

        // Vérifiez si une capture existe
        board(intermediate.row)(intermediate.col).exists(_.owner != currentPlayer)
      }
    } else {
      // Retourner tous les mouvements possibles (aucune capture globale disponible)
      possibleMoves
    }
  }

  // Calculer les mouvements possibles pour une pièce
  def calculatePossibleMoves(state: State, position: Position, hasMoved: Boolean): Vector[Position] = 
    val board = state.board
    val size = board.length
    val currentPlayer = state.currentPlayer
  
    // Vérifie si une position est valide (dans les limites du plateau)
    def isWithinBounds(pos: Position): Boolean =
      pos.row >= 0 && pos.row < size && pos.col >= 0 && pos.col < size

    // Vérifie si une case est vide
    def isEmpty(pos: Position): Boolean =
      isWithinBounds(pos) && board(pos.row)(pos.col).isEmpty

    // Vérifie si une case contient une pièce ennemie
    def isEnemyPiece(pos: Position, owner: UserId): Boolean =
      isWithinBounds(pos) && board(pos.row)(pos.col).exists(_.owner != owner)

    // Génère tous les mouvements possibles pour un pion classique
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

    def capturedPiecesPositions(from: Position, to: Position): Vector[Position] = 
      val dr = (to.row - from.row).sign
      val dc = (to.col - from.col).sign
      val steps = (to.row - from.row).abs - 1

      (1 to steps).map(i => Position(from.row + i * dr, from.col + i * dc)).toVector
        .filter(pos => state.board(pos.row)(pos.col).isDefined)

    if (!isValidMove(state, from, to)) throw new IllegalArgumentException("Invalid move.")

    // Met à jour le plateau en supprimant la pièce de la position initiale
    val clearedBoard = board.updated(from.row, board(from.row).updated(from.col, None))

    // Vérifie les captures
    val capturedPositions = capturedPiecesPositions(from, to)
    val boardAfterCapture = capturedPositions.foldLeft(clearedBoard) { (updatedBoard, pos) =>
      updatedBoard.updated(pos.row, updatedBoard(pos.row).updated(pos.col, None))
    }

    val capturesCount = capturedPositions.size
    val updatedCapturedPieces = state.capturedPieces.updated(
      state.currentPlayer,
      state.capturedPieces(state.currentPlayer) + capturesCount
    )

    // Vérifie la promotion
    val promotedPiece =
      if (piece.pieceType == PieceType.Man && (to.row == 0 || to.row == board.size - 1)) {
        piece.copy(pieceType = PieceType.King)
      } else {
        piece
      }

    // Ajoute la pièce déplacée à la nouvelle position
    val updatedBoard = boardAfterCapture.updated(to.row, boardAfterCapture(to.row).updated(to.col, Some(promotedPiece)))

    // Vérifie si la pièce a capturé
    val hasCaptured = capturesCount > 0

    // Calcul des mouvements possibles pour le prochain tour avec la même pièce
    val newPossibleMoves =
      if (hasCaptured) calculatePossibleMoves(
        state.copy(board = updatedBoard),
        to,
        hasMoved = true
      ).filter { target =>
        // Seules les captures sont autorisées si la pièce peut rejouer
        val dr = (target.row - to.row).sign
        val dc = (target.col - to.col).sign
        val intermediate = Position(to.row + dr, to.col + dc)
        updatedBoard(intermediate.row)(intermediate.col).exists(_.owner != state.currentPlayer)
      } else Vector.empty

    // Si la pièce peut encore capturer, la phase reste MoveSelection
    if (newPossibleMoves.nonEmpty) {
      state.copy(
        board = updatedBoard,
        currentPlayer = state.currentPlayer,
        capturedPieces = updatedCapturedPieces,
        possibleMoves = newPossibleMoves,
        phase = GamePhase.MoveSelection 
      )
    } else {
      // Sinon, on passe au joueur suivant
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





