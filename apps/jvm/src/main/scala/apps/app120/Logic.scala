package apps.app120

import cs214.webapp.*
import cs214.webapp.server.StateMachine
import scala.util.{Try, Success, Failure}

class Logic extends StateMachine[Event, State, View]:

  override val appInfo: AppInfo = AppInfo(
    id = "app120",
    name = "Checkers Game",
    description = "A classic checkers game with promotion to kings.",
    year = 2024
  )

  override val wire: AppWire[Event, View] = Wire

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
      phase = GamePhase.PieceSelection
    )

  // Transition (gestion des événements)
  override def transition(state: State)(
      userId: UserId,
      event: Event
  ): Try[Seq[Action[State]]] = Try {
    if state.phase == GamePhase.Finished(winner) then
      throw IllegalMoveException(s"Game has already finished, $winner has won !")

    if state.currentPlayer != userId then
      throw IllegalMoveException("Not your turn.")

    event match
      case Event.SelectPiece(position) =>
        state.board.lift(position.row).flatMap(_.lift(position.col)) match
          case Some(Some(piece)) if piece.owner == userId =>
            val newPossibleMoves = calculatePossibleMoves(state, position)
            val newState = state.copy(possibleMoves = newPossibleMoves, phase = GamePhase.MoveSelection)
            Seq(Action.Render(newState))
          case _ => throw IllegalMoveException("Invalid piece selection.")

      case Event.MovePiece(from, to) =>
        if state.phase != GamePhase.PieceSelected then
          throw IllegalMoveException(s"Please choose a piece.")
        applyMove(state, from, to).map { newState =>
          Seq(Action.Render(newState))
        }.getOrElse {
          throw IllegalMoveException("Invalid move.")
        }
  }

  // Projection : Vue spécifique pour le joueur
  override def project(state: State)(userId: UserId): View = {
    // Projection du plateau
    val boardView = state.board.map(_.map {
      case Some(piece) =>
        Some(PieceView(
          pieceType = piece.pieceType,
          isYours = piece.owner == userId // Indique si la pièce appartient au joueur
        ))
      case None => None
    })
    // Détermine le gagnant si le jeu est terminé
    val winner = state.phase match {
      case GamePhase.Finished(winnerOption) => winnerOption
      case _ => None
    }
    // Création de la vue
    View(
      board = boardView,
      currentPlayer = state.currentPlayer,    // Joueur dont c'est le tour
      possibleMoves = state.possibleMoves,    // Coups possibles pour la pièce sélectionnée
      phase = state.phase,                    // Phase actuelle du jeu
      winner = winner                         // Gagnant si la partie est terminée
    )
  }
