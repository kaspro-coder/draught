package apps.app120

import cs214.webapp.*
import cs214.webapp.client.*
import scalatags.JsDom.all
import scalatags.JsDom.all.*
import cs214.webapp.client.graphics.*
import org.scalajs.dom

import scala.scalajs.js.annotation.{JSExportAll, JSExportTopLevel}

@JSExportTopLevel("app120")
object UI extends WSClientApp:

  def appId: String = "app120"

  def uiId: String = "html"

  def init(userId: UserId, sendMessage: ujson.Value => Unit, target: Target): ClientAppInstance =
    Instance(userId, sendMessage, target)

class Instance(userId: UserId, sendMessage: ujson.Value => Unit, target: Target)
  extends StateMachineClientAppInstance[Event, View](userId, sendMessage, target):

    override val wire: AppWire[Event, View] = Wire
    private var selectedPiecePosition: Option[Position] = None

    override def render(userId: UserId, view: View): Frag =
        frag(
            h2(b("Draughts: ")),
            renderView(userId, view)
        )

    def renderView(userId: UserId, view: View): Frag =
        if (userId == view.players.head) {
            // Player 1 joue en bas
            frag(
                div(cls := "players-info")(
                    div(cls := s"player-info ${if (view.players.last == view.currentPlayer) "current-player" else ""}")(
                        b("Player 2: "), view.players.last
                    )
                ),
                renderBoard(view.board, view.possibleMoves, view.players, view.currentPlayer),
                div(cls := "players-info")(
                    div(cls := s"player-info ${if (view.players.head == view.currentPlayer) "current-player" else ""}")(
                        b("Player 1: "), view.players.head
                    )
                )
            )
        } else {
            // Player 2 joue en bas
            frag(
                div(cls := "players-info")(
                    div(cls := s"player-info ${if (view.players.head == view.currentPlayer) "current-player" else ""}")(
                        b("Player 1: "), view.players.head
                    )
                ),
                renderBoard(view.board, view.possibleMoves, view.players, view.currentPlayer),
                div(cls := "players-info")(
                    div(cls := s"player-info ${if (view.players.last == view.currentPlayer) "current-player" else ""}")(
                        b("Player 2: "), view.players.last
                    )
                )
            )
        }


    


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

    def renderPiece(piece: Piece, players: Seq[UserId]): String = 
        if piece.pieceType == PieceType.Man then
            if piece.owner == players.head then "⚪" else "⚫"
        else
            if piece.owner == players.head then "♕" else "♛"

    override def css: String = super.css +
     """|.players-info {
        |   display: flex;
        |   justify-content: space-between;
        |   margin: 10px 0;
        |   font-size:1.2rem;
        |   font-weight: bold;
        |   text-align:center;
        |}
        |.player-info{
        |   flex: 1;
        |   text-align:center;
        |}
        |.player-info.current-player {
        |   color: green;
        |}
        |.draughts-board {
        |   border-collapse: collapse;
        |   margin: auto;
        |   width: 100%;
        |   max-width: 500px;
        |   aspect-ratio: 1; 
        | }
        | .draughts-board td {
        |   width: calc(100% / 8); 
        |   height: calc(100% / 8); 
        |   text-align: center;
        |   vertical-align: middle;
        |   font-size: 2rem;
        |   font-family: "Noto Color Emoji", "Apple Color Emoji", "Segoe UI Emoji", sans-serif;
        |   border: 1px solid #444; 
        |   box-sizing: border-box;
        | }
        | .draughts-board tr:nth-child(even) td:nth-child(odd),
        | .draughts-board tr:nth-child(odd) td:nth-child(even) {
        |   background-color: #b58863; /* Case sombre */
        | }
        |
        | .draughts-board tr:nth-child(even) td:nth-child(even),
        | .draughts-board tr:nth-child(odd) td:nth-child(odd) {
        |   background-color: #eeeeec; /* Case claire */
        | }
        | .draughts-board .piece {
        |   cursor: pointer;
        | }
        | .draughts-board .piece.player1 {
        |   color: #ffffff;
        |   text-shadow: 1px 1px 2px #000; 
        | }
        | .draughts-board .piece.player2 {
        |   color: #000000; 
        | }
        | .draughts-board .empty-cell {
        |   pointer-events: none; 
        | }
        | .draughts-board .possible-move {
        |   cursor: pointer;
        | }
        """.stripMargin
