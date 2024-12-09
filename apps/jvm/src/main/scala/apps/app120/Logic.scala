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

  // Calculer les mouvements possibles pour une pièce
  def calculatePossibleMoves(
    state: State,
    position: Position,
    hasMoved: Boolean
  ): Vector[Position] = {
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
    val directions = Vector((-1, -1), (-1, 1)) ++ // Diagonales vers l'avant
      (if (piece.pieceType == PieceType.King) Vector((1, -1), (1, 1)) else Vector()) // Ajout des diagonales vers l'arrière pour les dames

    directions.flatMap { case (dr, dc) =>
      val target = Position(from.row + dr, from.col + dc)
      val jump = Position(from.row + 2 * dr, from.col + 2 * dc)

      if (isEnemyPiece(target, piece.owner) && isEmpty(jump)) Vector(jump) // Capture possible
      else if (isEmpty(target) && !hasMoved) Vector(target) // Mouvement simple (si pas déjà bougé)
      else Vector.empty
    }
  }
  def kingMoves(piece: Piece, from: Position): Vector[Position] = {
    val directions = Vector((-1, -1), (-1, 1), (1, -1), (1, 1))

    directions.flatMap { case (dr, dc) =>
      LazyList
        .from(1)
        .map(i => Position(from.row + i * dr, from.col + i * dc))
        .takeWhile(isWithinBounds)
        .span(pos => isEmpty(pos))
        ._1 ++ // Ajoute les mouvements simples dans une direction
        LazyList.from(1).map(i => Position(from.row + i * dr, from.col + i * dc))
          .dropWhile(isEmpty)
          .take(1) // Capture la première pièce ennemie si possible
    }
  }
  }
    
  private def applyMove(state: State, from: Position, to: Position): Try[State] = Try {
  val board = state.board
  val piece = board(from.row)(from.col).getOrElse(
    throw new IllegalArgumentException("No piece at the source position.")
  )

  if (!isValidMove(state, from, to)) {
    throw new IllegalArgumentException("Invalid move.")
  }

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
    ) else Vector.empty

  // Si la pièce peut rejouer, la phase reste MoveSelection
  if (newPossibleMoves.nonEmpty) {
    state.copy(
      board = updatedBoard,
      currentPlayer = state.currentPlayer,
      capturedPieces = updatedCapturedPieces,
      possibleMoves = newPossibleMoves,
      phase = GamePhase.MoveSelection // Le joueur continue à jouer
    )
  } else {
    // Sinon, on passe au joueur suivant
    val nextPlayer = state.capturedPieces.keys.find(_ != state.currentPlayer).getOrElse(state.currentPlayer)
    state.copy(
      board = updatedBoard,
      currentPlayer = nextPlayer,
      capturedPieces = updatedCapturedPieces,
      possibleMoves = Vector.empty,
      phase = GamePhase.PieceSelection // Le joueur suivant doit sélectionner une pièce
    )
  }
}




