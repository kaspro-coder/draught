package apps.app120

import cs214.webapp.*
import cs214.webapp.client.*
import scalatags.JsDom.all
import scalatags.JsDom.all.*
import cs214.webapp.client.graphics.*
import org.scalajs.dom

import scala.scalajs.js.annotation.{JSExportAll, JSExportTopLevel}

/**
 * Entry point for the Draughts game client-side application.
 * Provides the user interface and interactions for the game.
 */
@JSExportTopLevel("app120")
object UI extends WSClientApp:
  /**
   * The unique identifier for this application.
   *
   * @return The application ID as a string.
   */
  def appId: String = "app120"

  /**
   * The unique identifier for the HTML container where the app will render.
   *
   * @return The container ID as a string.
   */
  def uiId: String = "html"

   /**
   * Initializes a new instance of the Draughts game client application.
   *
   * @param userId The ID of the user.
   * @param sendMessage Function to send messages to the server.
   * @param target The target rendering element.
   * @return An instance of the game client application.
   */
  def init(userId: UserId, sendMessage: ujson.Value => Unit, target: Target): ClientAppInstance =
    Instance(userId, sendMessage, target)
/**
 * Represents a client-side instance of the Draughts game.
 *
 * @param userId The ID of the user.
 * @param sendMessage Function to send messages to the server.
 * @param target The target rendering element.
 */
class Instance(userId: UserId, sendMessage: ujson.Value => Unit, target: Target)
  extends StateMachineClientAppInstance[Event, View](userId, sendMessage, target):

    override val wire: AppWire[Event, View] = Wire
    private var selectedPiecePosition: Option[Position] = None

    /**
     * Renders the entire application interface, including the board and game status.
     *
     * @param userId The ID of the user.
     * @param view The current view of the game.
     * @return The rendered HTML fragment.
     */
    override def render(userId: UserId, view: View): Frag =
        frag(
            h2(b("Draughts: ")),
            renderView(userId, view),
            view.winner.map(status => renderGameOverDialog(status == userId)).getOrElse(frag())
        )

    /**
     * Renders the main view of the game, including the board and player information.
     *
     * @param userId The ID of the user.
     * @param view The current view of the game.
     * @return The rendered HTML fragment for the game view.
     */
    def renderView(userId: UserId, view: View): Frag =
        frag(
            div(cls := "game-container")(
                div(cls := "eaten-pieces-left")(
                    renderEatenPieces(view.capturedPieces, view.players) // Affiche les pièces capturées
                ),
                div(cls := "game-content")(
                    // Informations sur l'adversaire en haut
                    div(cls := "players-info top")(
                        div(cls := s"player-info ${if (view.players.find(_ != userId).contains(view.currentPlayer)) "current-player" else ""}")(
                            b("Opponent: "), 
                            view.players.find(_ != userId).getOrElse("Unknown")
                        )
                    ),
                    renderBoard(view.board, view.possibleMoves, view.players, view.currentPlayer),
                    // Informations sur le joueur en bas
                    div(cls := "players-info bottom")(
                        div(cls := s"player-info ${if (view.currentPlayer == userId) "current-player" else ""}")(
                            b("You: "), 
                            userId
                        )
                    )
                ),
                div(cls := "game-info")(
                    div(cls := s"timer ${if (view.players.find(_ != userId).contains(view.currentPlayer)) "current-player" else ""}")(
                        formatTimer(view.timers.getOrElse(view.players.find(_ != userId).getOrElse("Unknown"), 0L))
                    ),
                    div(cls := s"timer ${if (view.currentPlayer == userId) "current-player" else ""}")(
                        formatTimer(view.timers.getOrElse(userId, 0L))
                    ),
                     button(cls := "btn btn-surrender", onclick := { () =>
                        sendEvent(Event.Surrender)
                    })(
                        span("🏳 ", "Surrender") // Drapeau blanc avec texte
                    )
                )
            )
        )

    /**
     * Renders the captured pieces for each player.
     *
     * @param capturedPieces A map of player IDs to the number of pieces they have captured.
     * @param players The list of players in the game.
     * @return The rendered HTML fragment showing captured pieces.
     */
    def renderEatenPieces(capturedPieces: Map[UserId, Int], players: Seq[UserId]): Frag =
        val difference = capturedPieces(players.last) - capturedPieces(players.head)

        if (userId == players.head) {
            // Player 1: Black pieces at the bottom, white pieces at the top
            div(cls := "eaten-pieces-info")(
                div(cls := "eaten-piece top")(
                    span(s"⚪ ${difference}")
                ),
                div(cls := "eaten-piece bottom")(
                    span(s"⚫ ${-difference}")
                )
            )
        } else {
            // Player 2: White pieces at the bottom, black pieces at the top
            div(cls := "eaten-pieces-info")(
                div(cls := "eaten-piece top")(
                    span(s"⚫ ${-difference}")
                ),
                div(cls := "eaten-piece bottom")(
                    span(s"⚪ ${difference}")
                )
            )
        }
    /**
     * Renders the game board and its pieces.
     *
     * @param board The current state of the game board.
     * @param possibleMoves The list of possible moves for the selected piece.
     * @param players The list of players in the game.
     * @param currPlayer The ID of the current player.
     * @return The rendered HTML fragment for the board.
     */
    def renderBoard(board: Vector[Vector[Option[Piece]]], possibleMoves: Vector[Position], players: Seq[UserId], currPlayer: UserId): Frag = 
        if(userId == players(1))
            frag(
                table(cls := "draughts-board")(
                board.zipWithIndex.map { (row, rowIndex) =>
                    tr(
                    row.zipWithIndex.map { (cell, colIndex) =>
                        val isPossibleMove = possibleMoves.contains(Position(rowIndex, colIndex))
                        td(cls := s"cell row-$rowIndex col-$colIndex")(
                        cell match
                            case Some(piece) =>
                                span(
                                    cls := s"piece ${piece.owner}",
                                    data.interactive := "interactive",
                                    onclick := { () =>
                                        selectedPiecePosition = Some(Position(rowIndex, colIndex))
                                        sendEvent(Event.SelectPiece(new apps.app120.Position(rowIndex, colIndex)))
                                    }
                                    )(
                                    renderPiece(piece, players)
                                )
                            case None if isPossibleMove && currPlayer == userId => 
                                span(
                                    cls := "possible-move",
                                    data.interactive := "interactive",
                                    onclick := { () =>
                                        selectedPiecePosition match
                                            case Some(from) =>
                                                sendEvent(Event.MovePiece(from, Position(rowIndex, colIndex)))
                                                selectedPiecePosition = None
                                            case _ =>
                                                throw new IllegalStateException("No piece selected for move.")
                                    }
                                )("•")
                            case None =>
                                span(cls := "empty-cell")(" ")
                        )
                    }
                    )
                }
                )
            )
        else
            frag(
                table(cls := "draughts-board")(
                board.reverse.zipWithIndex.map { (row, reversedRowIndex) =>
                    val rowIndex = board.length - 1 - reversedRowIndex
                    tr(
                    row.reverse.zipWithIndex.map { (cell, reversedColIndex) =>
                        val colIndex = row.length - 1 - reversedColIndex
                        val isPossibleMove = possibleMoves.contains(Position(rowIndex, colIndex))
                        td(cls := s"cell row-$rowIndex col-$colIndex")(
                        cell match
                            case Some(piece) =>
                                span(
                                    cls := s"piece ${piece.owner}",
                                    data.interactive := "interactive",
                                    onclick := { () =>
                                        selectedPiecePosition = Some(Position(rowIndex, colIndex))
                                        sendEvent(Event.SelectPiece(new apps.app120.Position(rowIndex, colIndex)))
                                    }
                                    )(
                                    renderPiece(piece, players)
                                )
                            case None if isPossibleMove && currPlayer == userId => 
                                span(
                                    cls := "possible-move",
                                    data.interactive := "interactive",
                                    onclick := { () =>
                                        selectedPiecePosition match
                                            case Some(from) =>
                                                sendEvent(Event.MovePiece(from, Position(rowIndex, colIndex)))
                                                selectedPiecePosition = None
                                            case _ =>
                                                throw new IllegalStateException("No piece selected for move.")
                                    }
                                )("•")
                            case None =>
                                span(cls := "empty-cell")(" ")
                        )
                    }
                    )
                }
                )
            )

    /**
     * Renders a piece as a string representation.
     *
     * @param piece The piece to render.
     * @param players The list of players in the game.
     * @return A string representing the piece.
     */
    def renderPiece(piece: Piece, players: Seq[UserId]): String = 
        if piece.pieceType == PieceType.Man then
            if piece.owner == players.head then "⚪" else "⚫"
        else
            if piece.owner == players.head then "♕" else "♛"
    
    /**
     * Formats the timer for display in minutes and seconds.
     *
     * @param timeInMillis The remaining time in milliseconds.
     * @return The formatted time as an HTML fragment.
     */        
    def formatTimer(timeInMillis: Long): Frag =
        val seconds = (timeInMillis / 1000) % 60
        val minutes = (timeInMillis / 1000) / 60
        frag(f"$minutes%02d:$seconds%02d")
    
    /**
     * Renders the game-over dialog with options for the user.
     *
     * @param status Indicates if the current user won the game.
     * @return The rendered HTML fragment for the game-over dialog.
     */
    def renderGameOverDialog(status: Boolean): Frag = 
    div(cls := "game-over-dialog")(
        div(cls := "game-over-content")(
            h3(if (status) "You won!" else "You lost!"),
            div(cls := "game-over-buttons")(
                button(cls := "btn btn-red", onclick := { () =>
                    // Redirige l'utilisateur vers le menu principal
                    dom.window.location.href = "http://localhost:8080"
                })("Main Menu"),
                button(cls := "btn btn-green", onclick := { () =>
                    // Action pour relancer la partie
                    sendEvent(Event.RestartGame)
                })("Play Again")
            )
        )
    )




    override def css: String = super.css +
     """|.players-info {
        |   display: flex;
        |   justify-content: space-between;
        |   margin: 10px 0;
        |   font-size:1.2rem;
        |   font-weight: bold;
        |   text-align:center;
        |   position: relative;
        |}
        |.player-info {
        |   flex: 1;
        |   text-align: center;
        |}
        |.player-info.current-player {
        |   color: green;
        |}
        |.game-container {
        |    display: flex;
        |    flex-direction: row;
        |    justify-content: flex-start;
        |    align-items: center;
        |    gap: 20px; /* Space between eaten pieces and board */
        |}
        |.game-info {
        |    margin-left: auto; /* Pousse le timer à droite si la largeur le permet */
        |    display: flex;
        |    flex-direction: column;
        |    align-items: flex-end;
        |    gap: 10px; /* Espace vertical entre les timers */
        |}
        |
        |.game-info .timer {
        |    display: inline-block;
        |    font-size: 1.5rem; /* Plus grand */
        |    font-weight: bold; /* Gras */
        |    color: #333;
        |    background-color: #f4f4f4; /* Fond clair */
        |    border: 2px solid #888; /* Bordure visible */
        |    border-radius: 8px; /* Coins arrondis */
        |    padding: 10px 20px; /* Espacement interne pour un aspect d'encadré */
        |    box-shadow: 0 0 5px rgba(0,0,0,0.1); /* Légère ombre portée */
        |    text-align: center;
        |}
        |.btn-surrender.small {
        |    width: 40px; /* Taille adaptée pour un bouton petit */
        |    height: 40px; /* Hauteur égale à la largeur pour un bouton carré */
        |    border: none; /* Pas de bordure visible */
        |    background-color: transparent; /* Fond transparent */
        |    font-size: 1.5rem; /* Taille du drapeau */
        |    display: flex; /* Centrer le contenu */
        |    justify-content: center;
        |    align-items: center;
        |    cursor: pointer; /* Afficher le pointeur de clic */
        |    padding: 0; /* Retirer les marges internes */
        |}
        |.btn-surrender.small:hover {
        |    background-color: rgba(200, 200, 200, 0.5); /* Légère mise en surbrillance au survol */
        |    border-radius: 50%; /* Rond au survol */
        |}
        |.eaten-pieces-left {
        |    display: flex;
        |    flex-direction: column;
        |    justify-content: space-between;
        |    align-items: center;
        |    width: 50px;
        |}
        |.eaten-piece {
        |    font-size: 1.5rem;
        |    font-weight: bold;
        |    margin: 10px 0;
        |    text-align: center;
        |}
        |.draughts-board {
        |   border-collapse: collapse;
        |   margin: auto;
        |   width: 100%;
        |   max-width: 500px;
        |   aspect-ratio: 1; 
        |   table-layout: fixed;
        |}
        |.draughts-board td {
        |   width: calc(100% / 8); 
        |   height: calc(100% / 8); 
        |   text-align: center;
        |   vertical-align: middle;
        |   font-size: 2rem;
        |   font-family: "Noto Color Emoji", "Apple Color Emoji", "Segoe UI Emoji", sans-serif;
        |   border: 1px solid #444; 
        |   box-sizing: border-box;
        |   padding: 0;
        |   margin: 0;
        |}
        |.draughts-board tr:nth-child(even) td:nth-child(odd),
        |.draughts-board tr:nth-child(odd) td:nth-child(even) {
        |   background-color: #b58863; /* Case sombre */
        |}
        |.draughts-board tr:nth-child(even) td:nth-child(even),
        |.draughts-board tr:nth-child(odd) td:nth-child(odd) {
        |   background-color: #eeeeec; /* Case claire */
        |}
        |.draughts-board .piece {
        |   cursor: pointer;
        |}
        |.draughts-board .piece.player1 {
        |   color: #ffffff;
        |   text-shadow: 1px 1px 2px #000; 
        |}
        |.draughts-board .piece.player2 {
        |   color: #000000; 
        |}
        |.draughts-board .empty-cell {
        |   pointer-events: none; 
        |}
        |.draughts-board .possible-move {
        |   cursor: pointer;
        |   color: green; 
        |}
        |.game-over-dialog {
        |    position: fixed;
        |    top: 0;
        |    left: 0;
        |    width: 100%;
        |    height: 100%;
        |    background-color: rgba(0, 0, 0, 0.7);
        |    display: flex;
        |    justify-content: center;
        |    align-items: center;
        |    z-index: 1000;
        |}
        |.game-over-content {
        |    background: white;
        |    padding: 20px;
        |    border-radius: 10px;
        |    text-align: center;
        |    box-shadow: 0 4px 8px rgba(0, 0, 0, 0.2);
        |}
        |.game-over-buttons {
        |    margin-top: 20px;
        |    display: flex;
        |    gap: 10px;
        |    justify-content: center;
        |}
        |.btn {
        |    padding: 10px 20px;
        |    border: none;
        |    border-radius: 5px;
        |    font-size: 1rem;
        |    cursor: pointer;
        |}
        |.btn-red {
        |    background-color: #ff4d4d;
        |    color: white;
        |}
        |.btn-green {
        |    background-color: #4caf50;
        |    color: white;
        |}
        
        |
        """.stripMargin
