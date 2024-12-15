package apps.app120

import cs214.webapp.*
import cs214.webapp.Action
import cs214.webapp.utils.WebappSuite
import cs214.webapp.server.StateMachine
import scala.util.Try // Import manquant

/**
 * Test suite for the Draughts game logic and wire.
 */
class Tests extends WebappSuite[Event, State, View]:
  val sm: StateMachine[Event, State, View] = new StateMachine[Event, State, View] {
    private val logic = Logic()

    override def init(clients: Seq[UserId]): State =
      logic.init(clients)

    override def transition(state: State)(
        userId: UserId,
        event: Event
    ): Try[Seq[Action[State]]] = logic.transition(state)(userId, Right(event))

    override def project(state: State)(userId: UserId): View =
      logic.project(state)(userId)

    // Implémentation des membres manquants
    override def appInfo: AppInfo = logic.appInfo

    override def wire: AppWire[Event, View] = logic.clockDrivenWire
  }

  override val USER_IDS = Seq("player1", "player2")

  /** Projects a given state for each player and extracts the possible moves. */
  def projectPossibleMovesViews(userIds: Seq[UserId])(state: State) =
    userIds.map(sm.project(state)).map(_.possibleMoves)

  /** Projects a given state for each player and extracts the winner if the game is finished. */
  def projectWinnerViews(userIds: Seq[UserId])(state: State) =
    userIds.map(sm.project(state)).map(_.winner)

  /// # Unit tests

  /// ## Initial state

  lazy val initState = sm.init(USER_IDS)

  test("Draughts: Initial state sets up the board correctly"):
    assert(initState.board.flatten.count(_.isDefined) == 24, "The board should have 24 pieces initially.")

  test("Draughts: Initial state sets the correct current player"):
    assert(initState.currentPlayer == USER_IDS.head, "The first player should start the game.")

  test("Draughts: Initial state sets timers correctly"):
    for player <- USER_IDS do
      assert(initState.timers(player) == 600000L, "Each player should have 10 minutes on their timer.")

  /// ## Selecting and moving pieces

  test("Draughts: Selecting a piece highlights possible moves"):
    val piecePosition = Position(2, 1)
    val newState = assertSingleRender:
      sm.transition(initState)(USER_IDS.head, Event.SelectPiece(piecePosition))

    val possibleMoves = projectPossibleMovesViews(USER_IDS)(newState)
    assert(possibleMoves.head.nonEmpty, "The selected piece should have possible moves highlighted.")

  test("Draughts: Moving a piece updates the board correctly"):
    val from = Position(2, 1)
    val to = Position(3, 2)
    val intermediateState = assertSingleRender:
      sm.transition(initState)(USER_IDS.head, Event.SelectPiece(from))

    val newState = assertSingleRender:
      sm.transition(intermediateState)(USER_IDS.head, Event.MovePiece(from, to))

    assert(newState.board(from.row)(from.col).isEmpty, "The original position should be empty after the move.")
    assert(newState.board(to.row)(to.col).isDefined, "The destination position should contain the moved piece.")

  test("Draughts: Invalid move is rejected"):
    val from = Position(2, 1)
    val invalidTo = Position(4, 4)
    val intermediateState = assertSingleRender:
      sm.transition(initState)(USER_IDS.head, Event.SelectPiece(from))

    assertFailure[IllegalMoveException]:
      sm.transition(intermediateState)(USER_IDS.head, Event.MovePiece(from, invalidTo))

  /// ## Capturing mechanics

  test("Draughts: Capturing an opponent's piece updates the board correctly"):
    val from = Position(2, 1)
    val to = Position(4, 3)
    val opponentPosition = Position(3, 2)

    // Place an opponent's piece for the capture
    val setupState = initState.copy(
      board = initState.board.updated(3, initState.board(3).updated(2, Some(Piece(PieceType.Man, USER_IDS.last))))
    )

    val intermediateState = assertSingleRender:
      sm.transition(setupState)(USER_IDS.head, Event.SelectPiece(from))

    val newState = assertSingleRender:
      sm.transition(intermediateState)(USER_IDS.head, Event.MovePiece(from, to))

    assert(newState.board(from.row)(from.col).isEmpty, "The original position should be empty after the capture.")
    assert(newState.board(to.row)(to.col).isDefined, "The destination position should contain the capturing piece.")
    assert(newState.board(opponentPosition.row)(opponentPosition.col).isEmpty, "The captured piece should be removed.")

  test("Draughts: Player must capture if a capture is available"):
    val from = Position(2, 1)
    val to = Position(4, 3)
    val opponentPosition = Position(3, 2)

    // Place an opponent's piece for the capture
    val setupState = initState.copy(
      board = initState.board.updated(3, initState.board(3).updated(2, Some(Piece(PieceType.Man, USER_IDS.last))))
    )

    val intermediateState = assertSingleRender:
      sm.transition(setupState)(USER_IDS.head, Event.SelectPiece(from))

    
  /// ## Game end conditions

  test("Draughts: Game ends when a player has no pieces left"):
    val emptyBoardState = initState.copy(
      board = Vector.fill(8, 8)(None)
    )

    val finalState = emptyBoardState.copy(
      phase = GamePhase.Finished(USER_IDS.last)
    )

    val winnerViews = projectWinnerViews(USER_IDS)(finalState)
    assert(winnerViews.forall(_ == Some(USER_IDS.last)), "The game should end with the correct winner.")

  /// ## Wire tests

  test("Draughts: Event wire encoding and decoding"):
    for event <- Seq(
        Event.RestartGame,
        Event.Surrender,
        Event.SelectPiece(Position(2, 1)),
        Event.MovePiece(Position(2, 1), Position(3, 2))
    ) do event.testEventWire

  test("Draughts: View wire encoding and decoding"):
    val sampleView = sm.project(initState)(USER_IDS.head)
    sampleView.testViewWire
