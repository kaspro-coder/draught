package apps.app120


import cs214.webapp.*
import ujson.*
import scala.util.{Try, Success, Failure}

/**
 * The `Wire` object provides serialization and deserialization logic
 * for events and views in the Draughts game. It implements the `AppWire`
 * interface to handle encoding and decoding of data between the server
 * and client.
 */
object Wire extends AppWire[Event, View]:


  import Event.*
  import PieceType.*
  import GamePhase.*


  // Handles the serialization and deserialization of `Event` objects.
  override object eventFormat extends WireFormat[Event]:
    
    /**
     * Encodes an `Event` into a JSON `Value`.
     *
     * @param event The event to encode.
     * @return The encoded JSON representation of the event.
     */
    override def encode(event: Event): Value =
      event match
        case SelectPiece(position) =>
          Obj("type" -> "SelectPiece", "position" -> positionFormat.encode(position))
        case MovePiece(from, to) =>
          Obj("type" -> "MovePiece", "from" -> positionFormat.encode(from), "to" -> positionFormat.encode(to))
        case RestartGame =>
          Obj("type" -> "RestartGame") 
        case Surrender =>
          Obj("type" -> "Surrender") 

    /**
     * Decodes a JSON `Value` into an `Event`.
     *
     * @param json The JSON value to decode.
     * @return A `Try` containing the decoded `Event` or a failure if decoding fails.
     */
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
          Success(RestartGame) 
        case "Surrender" =>
          Success(Surrender) 
        case unknown =>
          Failure(DecodingException(s"Invalid Event type: $unknown"))
      }

  // Handles the serialization and deserialization of `View` objects.
  override object viewFormat extends WireFormat[View]:
    object LongWire extends WireFormat[Long]:
      /**
       * Encodes a `Long` value into a JSON `Value`.
       *
       * @param t The long value to encode.
       * @return The encoded JSON representation.
       */
      def encode(t: Long): ujson.Value = Num(t.toDouble)
      /**
       * Decodes a JSON `Value` into a `Long`.
       *
       * @param js The JSON value to decode.
       * @return A `Try` containing the decoded `Long` or a failure if decoding fails.
       */
      def decode(js: ujson.Value): Try[Long] = Try(js.num.toLong)

    private val boardFormat = VectorWire(VectorWire(OptionWire(pieceFormat)))
    private val userIdFormat = StringWire
    private val movesFormat = VectorWire(positionFormat)
    private val playersFormat = SeqWire(userIdFormat)
    private val capturedPiecesFormat = MapWire(userIdFormat, IntWire)
    private val timersFormat =  MapWire(userIdFormat, LongWire)
    private val winnerFormat = OptionWire(StringWire)

    /**
     * Encodes a `View` into a JSON `Value`.
     *
     * @param view The view to encode.
     * @return The encoded JSON representation of the view.
     */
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

     /**
     * Decodes a JSON `Value` into a `View`.
     *
     * @param json The JSON value to decode.
     * @return A `Try` containing the decoded `View` or a failure if decoding fails.
     */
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


  // Handles the serialization and deserialization of `Position` objects.
  private object positionFormat extends WireFormat[Position]:
    /**
     * Encodes a `Position` into a JSON `Value`.
     *
     * @param pos The position to encode.
     * @return The encoded JSON representation of the position.
     */
    override def encode(pos: Position): Value =
      Obj("row" -> pos.row, "col" -> pos.col)

    /**
     * Decodes a JSON `Value` into a `Position`.
     *
     * @param json The JSON value to decode.
     * @return A `Try` containing the decoded `Position` or a failure if decoding fails.
     */
    override def decode(json: Value): Try[Position] =
      for
        row <- Try(json("row").num.toInt)
        col <- Try(json("col").num.toInt)
      yield Position(row, col)


  // Handles the serialization and deserialization of `Piece` objects.
  private object pieceFormat extends WireFormat[Piece]:

    /**
     * Encodes a `Piece` into a JSON `Value`.
     *
     * @param piece The piece to encode.
     * @return The encoded JSON representation of the piece.
     */
    override def encode(piece: Piece): Value =
      Obj(
        "pieceType" -> pieceTypeFormat.encode(piece.pieceType),
        "owner" -> StringWire.encode(piece.owner)
      )

    /**
     * Decodes a JSON `Value` into a `Piece`.
     *
     * @param json The JSON value to decode.
     * @return A `Try` containing the decoded `Piece` or a failure if decoding fails.
     */
    override def decode(json: Value): Try[Piece] =
      for
        pieceType <- pieceTypeFormat.decode(json("pieceType"))
        owner <- StringWire.decode(json("owner"))
      yield Piece(pieceType, owner)


  // Handles the serialization and deserialization of `PieceType` objects.
  private object pieceTypeFormat extends WireFormat[PieceType]:
    /**
     * Encodes a `PieceType` into a JSON `Value`.
     *
     * @param pieceType The piece type to encode.
     * @return The encoded JSON representation of the piece type.
     */
    override def encode(pieceType: PieceType): Value =
      pieceType match
        case Man  => Str("Man")
        case King => Str("King")

    /**
     * Decodes a JSON `Value` into a `PieceType`.
     *
     * @param json The JSON value to decode.
     * @return A `Try` containing the decoded `PieceType` or a failure if decoding fails.
     */
    override def decode(json: Value): Try[PieceType] =
      Try(json.str).flatMap {
        case "Man"  => Success(Man)
        case "King" => Success(King)
        case unknown =>
          Failure(DecodingException(s"Invalid PieceType: $unknown"))
      }
  





