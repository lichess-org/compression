package org.lichess.compression.game

// Scores are positive and unique in each position, and allow efficiently
// deriving the respective move.
opaque type ScoredMove = Int

object ScoredMove:
  def apply(
      color: Color,
      pawnAttacks: Bitboard,
      role: Role,
      from: Square,
      capture: Boolean,
      to: Square,
      promotion: Option[Role] = None
  ): ScoredMove =
    val table = color.fold(0, 6 * 64) + role.index * 64

    (promotion.fold(0)(_.index) << 26) +
      (if capture then 1 << 25 else 0) +
      ((if pawnAttacks.contains(to) then 5 - role.index else 6) << 22) +
      TO_SCORES(table + to.value) +
      FROM_SCORES(table + from.value)

  def fromScore(score: Int): ScoredMove = score

  extension (move: ScoredMove)
    def score: Int = move

    def from: Square = Square(move & 63)

    def to: Square = Square((move >> 6) & 63)

    def capture: Boolean = (move & (1 << 25)) != 0

    def promotion: Option[Role] = Option.when((move >> 26) != 0)(Role.fromOrdinal(move >> 26))

    // Requires the board before the move.
    def moveType(board: Board): MoveType =
      // Castling moves target the own rook.
      if capture == board.occupied.contains(to) then MoveType.NORMAL
      else if capture then MoveType.EN_PASSANT
      else MoveType.CASTLING

    // Requires the board before the move.
    def toMove(board: Board): Option[Move] =
      board.roleAt(from).map(role => Move(moveType(board), role, from, capture, to, promotion))

  // format: off
  private val PSQT: Array[Array[Int]] = Array(
    // Pawn
    Array(
        0,   0,   0,   0,   0,   0,   0,   0,
       50,  50,  50,  50,  50,  50,  50,  50,
       10,  10,  20,  30,  30,  20,  10,  10,
        5,   5,  10,  25,  25,  10,   5,   5,
        0,   0,   0,  20,  21,   0,   0,   0,
        5,  -5, -10,   0,   0, -10,  -5,   5,
        5,  10,  10, -31, -31,  10,  10,   5,
        0,   0,   0,   0,   0,   0,   0,   0
    ),
    // Knight
    Array(
      -50, -40, -30, -30, -30, -30, -40, -50,
      -40, -20,   0,   0,   0,   0, -20, -40,
      -30,   0,  10,  15,  15,  10,   0, -30,
      -30,   5,  15,  20,  20,  15,   5, -30,
      -30,   0,  15,  20,  20,  15,   0, -30,
      -30,   5,  10,  15,  15,  11,   5, -30,
      -40, -20,   0,   5,   5,   0, -20, -40,
      -50, -40, -30, -30, -30, -30, -40, -50
    ),
    // Bishop
    Array(
      -20, -10, -10, -10, -10, -10, -10, -20,
      -10,   0,   0,   0,   0,   0,   0, -10,
      -10,   0,   5,  10,  10,   5,   0, -10,
      -10,   5,   5,  10,  10,   5,   5, -10,
      -10,   0,  10,  10,  10,  10,   0, -10,
      -10,  10,  10,  10,  10,  10,  10, -10,
      -10,   5,   0,   0,   0,   0,   5, -10,
      -20, -10, -10, -10, -10, -10, -10, -20
    ),
    // Rook
    Array(
        0,   0,   0,   0,   0,   0,   0,   0,
        5,  10,  10,  10,  10,  10,  10,   5,
       -5,   0,   0,   0,   0,   0,   0,  -5,
       -5,   0,   0,   0,   0,   0,   0,  -5,
       -5,   0,   0,   0,   0,   0,   0,  -5,
       -5,   0,   0,   0,   0,   0,   0,  -5,
       -5,   0,   0,   0,   0,   0,   0,  -5,
        0,   0,   0,   5,   5,   0,   0,   0
    ),
    // Queen
    Array(
      -20, -10, -10,  -5,  -5, -10, -10, -20,
      -10,   0,   0,   0,   0,   0,   0, -10,
      -10,   0,   5,   5,   5,   5,   0, -10,
       -5,   0,   5,   5,   5,   5,   0,  -5,
        0,   0,   5,   5,   5,   5,   0,  -5,
      -10,   5,   5,   5,   5,   5,   0, -10,
      -10,   0,   5,   0,   0,   0,   0, -10,
      -20, -10, -10,  -5,  -5, -10, -10, -20
    ),
    // King
    Array(
      -30, -40, -40, -50, -50, -40, -40, -30,
      -30, -40, -40, -50, -50, -40, -40, -30,
      -30, -40, -40, -50, -50, -40, -40, -30,
      -30, -40, -40, -50, -50, -40, -40, -30,
      -20, -30, -30, -40, -40, -30, -30, -20,
      -10, -20, -20, -20, -20, -20, -20, -10,
       20,  20,   0,   0,   0,   0,  20,  20,
        0,  30,  10,   0,   0,  10,  30,   0
    )
  )
  // format: on

  // Contributions of the origin and target squares, by color, role and square.
  private val FROM_SCORES = squareScores((value, square) => (512 - value << 12) + square.value)
  private val TO_SCORES   = squareScores((value, square) => (value << 12) + (square.value << 6))

  private def squareScores(score: (Int, Square) => Int): Array[Int] =
    (for
      color  <- Array(Color.WHITE, Color.BLACK)
      values <- PSQT
      square <- Square.ALL
    yield score(values(color.fold(square.mirror, square).value), square)).toArray
