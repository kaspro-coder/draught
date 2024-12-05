package apps.app120

import cs214.webapp.*
import cs214.webapp.server.StateMachine
import scala.util.Try

class Logic extends StateMachine[Event, State, View]:

  val appInfo: AppInfo = AppInfo(
    id = "app120",
    name = "DameScala",
    description = "Un jeu de dames multijoueur stratégique.",
    year = 2024
  )

  override val wire = app120.Wire

  /** Initialise l'état de l'application. */
  override def init(clients: Seq[UserId]): State =
    val initialBoard = generateInitialBoard(clients)
    State(
      board = initialBoard,
      currentPlayer = clients.head, // Le premier joueur commence
      capturedPieces = clients.map(_ -> 0).toMap,
      phase = GamePhase.Ongoing
    )
  
    // Génère le plateau initial avec les pièces correctement positionnées
  private def generateInitialBoard(clients: Seq[UserId]): Vector[Vector[Option[Piece]]] =
    val player1 = clients.head // Premier joueur
    val player2 = clients(1)   // Deuxième joueur 
    Vector.tabulate(8, 8) { (row, col) =>
      if ((row < 3 || row > 4) && (row + col) % 2 == 1) 
        Some(Piece(PieceType.Man, if (row < 3) player1 else player2))
      else None
    }


