package apps.app120


import cs214.webapp.*
import ujson.*
import scala.util.{Try, Success, Failure}


object Wire extends AppWire[Event, View]:


  import Event.*
  import PieceType.*
  import GamePhase.*


  // Format pour les événements
  override object eventFormat extends WireFormat[Event]:

    override def encode(event: Event): Value =
      event match
        case SelectPiece(position) =>
          Obj("type" -> "SelectPiece", "position" -> positionFormat.encode(position))
        case MovePiece(from, to) =>
          Obj("type" -> "MovePiece", "from" -> positionFormat.encode(from), "to" -> positionFormat.encode(to))
        case RestartGame =>
          Obj("type" -> "RestartGame") // Pas de données spécifiques pour RestartGame
        case Surrender =>
          Obj("type" -> "Surrender") // Encodage pour abandon

    override def decode(json: Value): Try[Event] =
      Try(json("type").str).flatMap {
        case "SelectPiece" =>
          positionFormat.decode(json("position")).map(SelectPiece.apply)
        case "MovePiece" =>
          for
            from <- positionFormat.decode(json("from"))
            to <- positionFormat.decode(json("to"))
          yield MovePiece(from, to)
        case "RestartGame" =>
          Success(RestartGame) // Pas de données spécifiques à décoder
        case "Surrender" =>
          Success(Surrender) // Décodage pour abandon
        case unknown =>
          Failure(DecodingException(s"Invalid Event type: $unknown"))
      }

  // Format pour les vues
  override object viewFormat extends WireFormat[View]:
    object LongWire extends WireFormat[Long]:
      def encode(t: Long): ujson.Value = Num(t.toDouble)
      def decode(js: ujson.Value): Try[Long] = Try(js.num.toLong)

    private val boardFormat = VectorWire(VectorWire(OptionWire(pieceFormat)))
    private val userIdFormat = StringWire
    private val movesFormat = VectorWire(positionFormat)
    private val playersFormat = SeqWire(userIdFormat)
    private val capturedPiecesFormat = MapWire(userIdFormat, IntWire)
    private val timersFormat =  MapWire(userIdFormat, LongWire)
    private val winnerFormat = OptionWire(StringWire)


    override def encode(view: View): Value =
      Obj(
        "board" -> boardFormat.encode(view.board),
        "currentPlayer" -> userIdFormat.encode(view.currentPlayer),
        "possibleMoves" -> movesFormat.encode(view.possibleMoves),
        "players" -> playersFormat.encode(view.players),
        "capturedPieces" -> capturedPiecesFormat.encode(view.capturedPieces),
        "timers" -> timersFormat.encode(view.timers),
        "winner" -> winnerFormat.encode(view.winner)
      )


    override def decode(json: Value): Try[View] =
      for
        board <- boardFormat.decode(json("board"))
        currentPlayer <- userIdFormat.decode(json("currentPlayer"))
        possibleMoves <- movesFormat.decode(json("possibleMoves"))
        players <- playersFormat.decode(json("players"))
        capturedPieces <- capturedPiecesFormat.decode(json("capturedPieces"))
        timers <- timersFormat.decode(json("timers"))
        winner <-winnerFormat.decode(json("winner"))
      yield View(board, currentPlayer, possibleMoves, players,capturedPieces, timers, winner)


  // Format pour les positions
  private object positionFormat extends WireFormat[Position]:
    override def encode(pos: Position): Value =
      Obj("row" -> pos.row, "col" -> pos.col)


    override def decode(json: Value): Try[Position] =
      for
        row <- Try(json("row").num.toInt)
        col <- Try(json("col").num.toInt)
      yield Position(row, col)


  // Format pour les pièces
  private object pieceFormat extends WireFormat[Piece]:
    override def encode(piece: Piece): Value =
      Obj(
        "pieceType" -> pieceTypeFormat.encode(piece.pieceType),
        "owner" -> StringWire.encode(piece.owner)
      )


    override def decode(json: Value): Try[Piece] =
      for
        pieceType <- pieceTypeFormat.decode(json("pieceType"))
        owner <- StringWire.decode(json("owner"))
      yield Piece(pieceType, owner)


  // Format pour PieceType
  private object pieceTypeFormat extends WireFormat[PieceType]:
    override def encode(pieceType: PieceType): Value =
      pieceType match
        case Man  => Str("Man")
        case King => Str("King")


    override def decode(json: Value): Try[PieceType] =
      Try(json.str).flatMap {
        case "Man"  => Success(Man)
        case "King" => Success(King)
        case unknown =>
          Failure(DecodingException(s"Invalid PieceType: $unknown"))
      }
  





