package org.lichess.compression.game

import scala.collection.mutable.HashMap

final class Board(
    var pawns: Bitboard = Bitboard(0xff00000000ff00L),
    var knights: Bitboard = Bitboard(0x4200000000000042L),
    var bishops: Bitboard = Bitboard(0x2400000000000024L),
    var rooks: Bitboard = Bitboard(0x8100000000000081L),
    var queens: Bitboard = Bitboard(0x800000000000008L),
    var kings: Bitboard = Bitboard(0x1000000000000010L),
    var white: Bitboard = Bitboard(0xffffL),
    var black: Bitboard = Bitboard(0xffff000000000000L),
    var turn: Boolean = true,
    var epSquare: Int = 0,
    var castlingRights: Bitboard = Bitboard(0x8100000000000081L)
):
  var occupied             = white | black
  var incrementalHash: Int = ZobristHash.hashPieces(this) ^ ZobristHash.hashTurn(this)

  def copy(): Board =
    val board =
      Board(pawns, knights, bishops, rooks, queens, kings, white, black, turn, epSquare, castlingRights)
    board.occupied = occupied
    board.incrementalHash = incrementalHash
    board

  private def isOccupied(square: Int): Boolean =
    this.occupied.contains(square)

  private def discard(square: Int): Unit =
    roleAt(square).foreach: role =>
      val mask = Bitboard.fromSquare(square)
      role match
        case Role.PAWN   => this.pawns ^= mask
        case Role.KNIGHT => this.knights ^= mask
        case Role.BISHOP => this.bishops ^= mask
        case Role.ROOK   => this.rooks ^= mask
        case Role.QUEEN  => this.queens ^= mask
        case Role.KING   => this.kings ^= mask
      val color = whiteAt(square)
      if color then this.white ^= mask else this.black ^= mask

      this.occupied ^= mask
      this.incrementalHash ^= ZobristHash.hashPiece(square, color, role)

  private def put(square: Int, color: Boolean, role: Role): Unit =
    discard(square)
    val mask = Bitboard.fromSquare(square)
    role match
      case Role.PAWN   => this.pawns ^= mask
      case Role.KNIGHT => this.knights ^= mask
      case Role.BISHOP => this.bishops ^= mask
      case Role.ROOK   => this.rooks ^= mask
      case Role.QUEEN  => this.queens ^= mask
      case Role.KING   => this.kings ^= mask

    if color then this.white ^= mask else this.black ^= mask

    this.occupied ^= mask
    this.incrementalHash ^= ZobristHash.hashPiece(square, color, role)

  def roleAt(square: Int): Option[Role] =
    if this.pawns.contains(square) then Some(Role.PAWN)
    else if this.knights.contains(square) then Some(Role.KNIGHT)
    else if this.bishops.contains(square) then Some(Role.BISHOP)
    else if this.rooks.contains(square) then Some(Role.ROOK)
    else if this.queens.contains(square) then Some(Role.QUEEN)
    else if this.kings.contains(square) then Some(Role.KING)
    else None

  def byRole(role: Role): Bitboard = role match
    case Role.PAWN   => this.pawns
    case Role.KNIGHT => this.knights
    case Role.BISHOP => this.bishops
    case Role.ROOK   => this.rooks
    case Role.QUEEN  => this.queens
    case Role.KING   => this.kings

  def whiteAt(square: Int): Boolean =
    this.white.contains(square)

  def zobristHash(): Int =
    this.incrementalHash ^ ZobristHash.hashCastling(this) ^ ZobristHash.hashEnPassant(this)

  def pieceMap(): Map[Int, Piece] =
    val map = HashMap[Int, Piece]()
    for sq <- this.occupied do roleAt(sq).foreach(role => map.put(sq, Piece(whiteAt(sq), role)))
    map.toMap

  def play(move: Move): Unit =
    this.epSquare = 0
    move.moveType match
      case MoveType.NORMAL =>
        if move.role == Role.PAWN && Math.abs(move.from - move.to) == 16 then
          val theirPawns = them() & this.pawns
          if theirPawns.nonEmpty then
            val sq = move.from + (if this.turn then 8 else -8)
            if (Bitboard.pawnAttacks(this.turn, sq) & theirPawns).nonEmpty then this.epSquare = sq

        if this.castlingRights.nonEmpty then
          if move.role == Role.KING then this.castlingRights &= Bitboard.RANKS(if this.turn then 7 else 0)
          else if move.role == Role.ROOK then this.castlingRights &= ~Bitboard.fromSquare(move.from)

          if move.capture then this.castlingRights &= ~Bitboard.fromSquare(move.to)

        discard(move.from)
        put(move.to, this.turn, move.promotion.getOrElse(move.role))

      case MoveType.CASTLING =>
        this.castlingRights &= Bitboard.RANKS(if this.turn then 7 else 0)
        val rookTo = Square.combine(if move.to < move.from then Square.D1 else Square.F1, move.to)
        val kingTo = Square.combine(if move.to < move.from then Square.C1 else Square.G1, move.from)
        discard(move.from)
        discard(move.to)
        put(rookTo, this.turn, Role.ROOK)
        put(kingTo, this.turn, Role.KING)

      case MoveType.EN_PASSANT =>
        discard(Square.combine(move.to, move.from))
        discard(move.from)
        put(move.to, this.turn, Role.PAWN)

    this.turn = !this.turn
    this.incrementalHash ^= ZobristHash.POLYGLOT(780)

  def us(): Bitboard =
    byColor(this.turn)

  def them(): Bitboard =
    byColor(!this.turn)

  def byColor(white: Boolean): Bitboard =
    if white then this.white else this.black

  private def getKing(white: Boolean): Int =
    (this.kings & byColor(white)).lsb

  private def sliderBlockers(king: Int): Bitboard =
    val snipers = them() & (
      Bitboard.rookAttacks(king, Bitboard.EMPTY) & (this.rooks ^ this.queens) |
        Bitboard.bishopAttacks(king, Bitboard.EMPTY) & (this.bishops ^ this.queens)
    )

    var blockers = Bitboard.EMPTY
    for sniper <- snipers do
      val between = Bitboard.BETWEEN(king)(sniper) & this.occupied
      if !between.moreThanOne then blockers |= between
    blockers

  def isCheck(): Boolean =
    attacksTo(getKing(this.turn), !this.turn).nonEmpty

  private def attacksTo(sq: Int, attacker: Boolean): Bitboard =
    attacksTo(sq, attacker, this.occupied)

  private def attacksTo(sq: Int, attacker: Boolean, occupied: Bitboard): Bitboard =
    byColor(attacker) & (
      Bitboard.rookAttacks(sq, occupied) & (this.rooks ^ this.queens) |
        Bitboard.bishopAttacks(sq, occupied) & (this.bishops ^ this.queens) |
        Bitboard.KNIGHT_ATTACKS(sq) & this.knights |
        Bitboard.KING_ATTACKS(sq) & this.kings |
        Bitboard.pawnAttacks(!attacker, sq) & this.pawns
    )

  def legalMoves(moves: MoveList): Unit =
    moves.clear()
    if this.epSquare != 0 then genEnPassant(moves)

    val king     = getKing(this.turn)
    val checkers = attacksTo(king, !this.turn)
    if checkers.isEmpty then
      val target = ~us()
      genNonKing(target, moves)
      genSafeKing(king, target, moves)
      genCastling(king, moves)
    else genEvasions(king, checkers, moves)

    val blockers = sliderBlockers(king)

    if blockers.nonEmpty || this.epSquare != 0 then moves.retain(isSafe(king, _, blockers))

  def hasLegalEnPassant(): Boolean =
    if this.epSquare == 0 then false
    else
      val moves = MoveList(2)
      genEnPassant(moves)

      val king     = getKing(this.turn)
      val blockers = sliderBlockers(king)
      moves.exists(isSafe(king, _, blockers))

  private def genNonKing(mask: Bitboard, moves: MoveList): Unit =
    genPawn(mask, moves)

    for
      from <- us() & this.knights
      to   <- Bitboard.KNIGHT_ATTACKS(from) & mask
    do moves.push(ScoredMove(this, Role.KNIGHT, from, isOccupied(to), to))

    for
      from <- us() & this.bishops
      to   <- Bitboard.bishopAttacks(from, this.occupied) & mask
    do moves.push(ScoredMove(this, Role.BISHOP, from, isOccupied(to), to))

    for
      from <- us() & this.rooks
      to   <- Bitboard.rookAttacks(from, this.occupied) & mask
    do moves.push(ScoredMove(this, Role.ROOK, from, isOccupied(to), to))

    for
      from <- us() & this.queens
      to   <- Bitboard.queenAttacks(from, this.occupied) & mask
    do moves.push(ScoredMove(this, Role.QUEEN, from, isOccupied(to), to))

  private def genSafeKing(king: Int, mask: Bitboard, moves: MoveList): Unit =
    for to <- Bitboard.KING_ATTACKS(king) & mask do
      if attacksTo(to, !this.turn).isEmpty then
        moves.push(ScoredMove(this, Role.KING, king, isOccupied(to), to))

  private def genEvasions(king: Int, checkers: Bitboard, moves: MoveList): Unit =
    val sliders  = checkers & (this.bishops ^ this.rooks ^ this.queens)
    var attacked = Bitboard.EMPTY
    for slider <- sliders do attacked |= Bitboard.RAYS(king)(slider) ^ Bitboard.fromSquare(slider)

    genSafeKing(king, ~us() & ~attacked, moves)

    if checkers.nonEmpty && !checkers.moreThanOne then
      val checker = checkers.lsb
      val target  = Bitboard.BETWEEN(king)(checker) | checkers
      genNonKing(target, moves)

  private def genPawn(mask: Bitboard, moves: MoveList): Unit =
    for
      from <- us() & this.pawns
      to   <- Bitboard.pawnAttacks(this.turn, from) & them() & mask
    do addPawnMoves(from, true, to, moves)

    val singleMoves =
      ~this.occupied & (if this.turn then (this.white & this.pawns) << 8 else (this.black & this.pawns) >>> 8)
    val doubleMoves =
      ~this.occupied & (if this.turn then singleMoves << 8 else singleMoves >>> 8) & Bitboard.RANKS(
        if this.turn then 3 else 4
      )

    for to <- singleMoves & mask do
      val from = to + (if this.turn then -8 else 8)
      addPawnMoves(from, false, to, moves)

    for to <- doubleMoves & mask do
      val from = to + (if this.turn then -16 else 16)
      moves.push(ScoredMove(this, Role.PAWN, from, false, to))

  private def addPawnMoves(from: Int, capture: Boolean, to: Int, moves: MoveList): Unit =
    if Square.rank(to) == (if this.turn then 7 else 0) then
      moves.push(ScoredMove(this, Role.PAWN, from, capture, to, Some(Role.QUEEN)))
      moves.push(ScoredMove(this, Role.PAWN, from, capture, to, Some(Role.KNIGHT)))
      moves.push(ScoredMove(this, Role.PAWN, from, capture, to, Some(Role.ROOK)))
      moves.push(ScoredMove(this, Role.PAWN, from, capture, to, Some(Role.BISHOP)))
    else moves.push(ScoredMove(this, Role.PAWN, from, capture, to))

  private def genEnPassant(moves: MoveList): Unit =
    for pawn <- us() & this.pawns & Bitboard.pawnAttacks(!this.turn, this.epSquare) do
      moves.push(ScoredMove(this, Role.PAWN, pawn, true, this.epSquare))

  private def genCastling(king: Int, moves: MoveList): Unit =
    for rook <- this.castlingRights & Bitboard.RANKS(if this.turn then 0 else 7) do
      val path = Bitboard.BETWEEN(king)(rook)
      if (path & this.occupied).isEmpty then
        val kingTo   = Square.combine(if rook < king then Square.C1 else Square.G1, king)
        val kingPath =
          Bitboard.BETWEEN(king)(kingTo) | Bitboard.fromSquare(kingTo) | Bitboard.fromSquare(king)
        val occupied = this.occupied ^ Bitboard.fromSquare(king)
        if kingPath.forall(attacksTo(_, !this.turn, occupied).isEmpty) then
          moves.push(ScoredMove(this, Role.KING, king, false, rook))

  private def isSafe(king: Int, move: ScoredMove, blockers: Bitboard): Boolean =
    move.moveType(this) match
      case MoveType.NORMAL =>
        !(us() & blockers).contains(move.from) || Square.aligned(move.from, move.to, king)
      case MoveType.EN_PASSANT =>
        var occupied = this.occupied
        occupied ^= Bitboard.fromSquare(move.from)
        occupied ^= Bitboard.fromSquare(Square.combine(move.to, move.from))
        occupied |= Bitboard.fromSquare(move.to)
        (Bitboard.rookAttacks(king, occupied) & them() & (this.rooks ^ this.queens)).isEmpty &&
        (Bitboard.bishopAttacks(king, occupied) & them() & (this.bishops ^ this.queens)).isEmpty
      case MoveType.CASTLING => true
