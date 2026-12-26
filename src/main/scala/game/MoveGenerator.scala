package org.lichess.compression.game

import java.util.Arrays

final private[game] class MoveGenerator(board: Board, king: Square):
  private val turn        = board.turn
  private val us          = board.us()
  private val them        = board.them()
  private val occupied    = board.occupied
  private val pinned      = board.sliderBlockers(king) & us
  private val pawnAttacks = (them & board.pawns).pawnAttacks(!turn)

  // Few positions have more legal moves, so this rarely has to grow.
  private var scores = new Array[Int](64)
  private var size   = 0

  def generate(): MoveList =
    val checkers = board.attacksTo(king, !turn)
    if checkers.isEmpty then
      genNonKing(~us)
      genKing(~us)
      genCastling()
    else genEvasions(checkers)
    board.epSquare.foreach(genEnPassant)
    MoveList(scores, size, checkers)

  private def push(role: Role, from: Square, to: Square, promotion: Option[Role] = None): Unit =
    push(ScoredMove(turn, pawnAttacks, role, from, them.contains(to), to, promotion))

  private def push(move: ScoredMove): Unit =
    if size == scores.length then scores = Arrays.copyOf(scores, 2 * size)
    scores(size) = move.score
    size += 1

  // Pinned pieces can move only on the line through the king.
  private def pinLine(from: Square): Bitboard =
    if pinned.contains(from) then Bitboard.ray(king, from) else Bitboard.ALL

  private def genNonKing(mask: Bitboard): Unit =
    genPawns(mask)

    for
      from <- us & board.knights & ~pinned
      to   <- Bitboard.knightAttacks(from) & mask
    do push(Role.KNIGHT, from, to)

    for
      from <- us & board.bishops
      to   <- Bitboard.bishopAttacks(from, occupied) & mask & pinLine(from)
    do push(Role.BISHOP, from, to)

    for
      from <- us & board.rooks
      to   <- Bitboard.rookAttacks(from, occupied) & mask & pinLine(from)
    do push(Role.ROOK, from, to)

    for
      from <- us & board.queens
      to   <- Bitboard.queenAttacks(from, occupied) & mask & pinLine(from)
    do push(Role.QUEEN, from, to)

  private def genPawns(mask: Bitboard): Unit =
    for
      from <- us & board.pawns
      to   <- Bitboard.pawnAttacks(turn, from) & them & mask & pinLine(from)
    do pushPawn(from, to)

    val singleMoves = ~occupied & (us & board.pawns).forward(turn)
    val doubleMoves = ~occupied & singleMoves.forward(turn) & Bitboard.RANKS(turn.fold(3, 4))

    for to <- singleMoves & mask do
      val from = to.forward(!turn)
      if pinLine(from).contains(to) then pushPawn(from, to)

    for to <- doubleMoves & mask do
      val from = to.forward(!turn).forward(!turn)
      if pinLine(from).contains(to) then push(Role.PAWN, from, to)

  private def pushPawn(from: Square, to: Square): Unit =
    if to.rank == (!turn).backRank then
      push(Role.PAWN, from, to, Some(Role.QUEEN))
      push(Role.PAWN, from, to, Some(Role.KNIGHT))
      push(Role.PAWN, from, to, Some(Role.ROOK))
      push(Role.PAWN, from, to, Some(Role.BISHOP))
    else push(Role.PAWN, from, to)

  private def genEnPassant(epSquare: Square): Unit =
    for pawn <- board.enPassantCapturers(epSquare) do
      if board.isSafeEnPassant(king, pawn, epSquare) then
        push(ScoredMove(turn, pawnAttacks, Role.PAWN, pawn, true, epSquare))

  private def genKing(mask: Bitboard): Unit =
    for to <- Bitboard.kingAttacks(king) & mask & ~pawnAttacks do
      if board.attacksTo(to, !turn).isEmpty then push(Role.KING, king, to)

  private def genEvasions(checkers: Bitboard): Unit =
    val sliders  = checkers & (board.bishops ^ board.rooks ^ board.queens)
    var attacked = Bitboard.EMPTY
    for slider <- sliders do attacked |= Bitboard.ray(king, slider) ^ Bitboard.fromSquare(slider)

    genKing(~us & ~attacked)

    for checker <- checkers.singleSquare do genNonKing(Bitboard.between(king, checker) | checkers)

  private def genCastling(): Unit =
    for rook <- board.castlingRights & Bitboard.RANKS(turn.backRank) do
      val path = Bitboard.between(king, rook)
      if (path & occupied).isEmpty then
        val kingTo   = (if rook < king then Square.C1 else Square.G1).withRankOf(king)
        val kingPath =
          Bitboard.between(king, kingTo) | Bitboard.fromSquare(kingTo) | Bitboard.fromSquare(king)
        val withoutKing = occupied ^ Bitboard.fromSquare(king)
        if kingPath.forall(board.attacksTo(_, !turn, withoutKing).isEmpty) then push(Role.KING, king, rook)
