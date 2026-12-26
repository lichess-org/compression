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
    var turn: Color = Color.WHITE,
    var epSquare: Option[Square] = None,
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

  private def isOccupied(square: Square): Boolean =
    this.occupied.contains(square)

  private def discard(square: Square): Unit =
    roleAt(square).foreach: role =>
      val mask = Bitboard.fromSquare(square)
      role match
        case Role.PAWN   => this.pawns ^= mask
        case Role.KNIGHT => this.knights ^= mask
        case Role.BISHOP => this.bishops ^= mask
        case Role.ROOK   => this.rooks ^= mask
        case Role.QUEEN  => this.queens ^= mask
        case Role.KING   => this.kings ^= mask
      val color = Color.fromWhite(this.white.contains(square))
      color.fold(this.white ^= mask, this.black ^= mask)

      this.occupied ^= mask
      this.incrementalHash ^= ZobristHash.hashPiece(square, color, role)

  private def put(square: Square, color: Color, role: Role): Unit =
    discard(square)
    val mask = Bitboard.fromSquare(square)
    role match
      case Role.PAWN   => this.pawns ^= mask
      case Role.KNIGHT => this.knights ^= mask
      case Role.BISHOP => this.bishops ^= mask
      case Role.ROOK   => this.rooks ^= mask
      case Role.QUEEN  => this.queens ^= mask
      case Role.KING   => this.kings ^= mask

    color.fold(this.white ^= mask, this.black ^= mask)

    this.occupied ^= mask
    this.incrementalHash ^= ZobristHash.hashPiece(square, color, role)

  def roleAt(square: Square): Option[Role] =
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

  def colorAt(square: Square): Option[Color] =
    if this.white.contains(square) then Some(Color.WHITE)
    else if this.black.contains(square) then Some(Color.BLACK)
    else None

  def pieceAt(square: Square): Option[Piece] =
    for
      color <- colorAt(square)
      role  <- roleAt(square)
    yield Piece(color, role)

  def zobristHash(): Int =
    this.incrementalHash ^ ZobristHash.hashCastling(this) ^ ZobristHash.hashEnPassant(this)

  def pieceMap(): Map[Square, Piece] =
    val map = HashMap[Square, Piece]()
    for sq <- this.occupied do pieceAt(sq).foreach(map.put(sq, _))
    map.toMap

  def play(move: Move): Unit =
    this.epSquare = None
    move.moveType match
      case MoveType.NORMAL =>
        if move.role == Role.PAWN && Math.abs(move.from.rank - move.to.rank) == 2 then
          val theirPawns = them() & this.pawns
          if theirPawns.nonEmpty then
            val sq = move.from.forward(this.turn)
            if (Bitboard.pawnAttacks(this.turn, sq) & theirPawns).nonEmpty then this.epSquare = Some(sq)

        if this.castlingRights.nonEmpty then
          if move.role == Role.KING then this.castlingRights &= Bitboard.RANKS((!this.turn).backRank)
          else if move.role == Role.ROOK then this.castlingRights &= ~Bitboard.fromSquare(move.from)

          if move.capture then this.castlingRights &= ~Bitboard.fromSquare(move.to)

        discard(move.from)
        put(move.to, this.turn, move.promotion.getOrElse(move.role))

      case MoveType.CASTLING =>
        this.castlingRights &= Bitboard.RANKS((!this.turn).backRank)
        val rookTo = (if move.to < move.from then Square.D1 else Square.F1).withRankOf(move.to)
        val kingTo = (if move.to < move.from then Square.C1 else Square.G1).withRankOf(move.from)
        discard(move.from)
        discard(move.to)
        put(rookTo, this.turn, Role.ROOK)
        put(kingTo, this.turn, Role.KING)

      case MoveType.EN_PASSANT =>
        discard(move.to.withRankOf(move.from))
        discard(move.from)
        put(move.to, this.turn, Role.PAWN)

    this.turn = !this.turn
    this.incrementalHash ^= ZobristHash.POLYGLOT(780)

  def us(): Bitboard =
    byColor(this.turn)

  def them(): Bitboard =
    byColor(!this.turn)

  def byColor(color: Color): Bitboard =
    color.fold(this.white, this.black)

  private def getKing(color: Color): Option[Square] =
    (this.kings & byColor(color)).first

  private def sliderBlockers(king: Square): Bitboard =
    val snipers = them() & (
      Bitboard.rookAttacks(king, Bitboard.EMPTY) & (this.rooks ^ this.queens) |
        Bitboard.bishopAttacks(king, Bitboard.EMPTY) & (this.bishops ^ this.queens)
    )

    var blockers = Bitboard.EMPTY
    for sniper <- snipers do
      val between = Bitboard.between(king, sniper) & this.occupied
      if !between.moreThanOne then blockers |= between
    blockers

  def isCheck(): Boolean =
    getKing(this.turn).exists(attacksTo(_, !this.turn).nonEmpty)

  private def attacksTo(sq: Square, attacker: Color): Bitboard =
    attacksTo(sq, attacker, this.occupied)

  private def attacksTo(sq: Square, attacker: Color, occupied: Bitboard): Bitboard =
    byColor(attacker) & (
      Bitboard.rookAttacks(sq, occupied) & (this.rooks ^ this.queens) |
        Bitboard.bishopAttacks(sq, occupied) & (this.bishops ^ this.queens) |
        Bitboard.knightAttacks(sq) & this.knights |
        Bitboard.kingAttacks(sq) & this.kings |
        Bitboard.pawnAttacks(!attacker, sq) & this.pawns
    )

  def legalMoves(moves: MoveList): Unit =
    moves.clear()
    getKing(this.turn).foreach: king =>
      this.epSquare.foreach(genEnPassant(_, moves))

      val checkers = attacksTo(king, !this.turn)
      if checkers.isEmpty then
        val target = ~us()
        genNonKing(target, moves)
        genSafeKing(king, target, moves)
        genCastling(king, moves)
      else genEvasions(king, checkers, moves)

      val blockers = sliderBlockers(king)

      if blockers.nonEmpty || this.epSquare.nonEmpty then moves.retain(isSafe(king, _, blockers))

  def legalEnPassant(): Option[Square] =
    for
      epSquare <- this.epSquare
      king     <- getKing(this.turn)
      moves = MoveList(2)
      _     = genEnPassant(epSquare, moves)
      if moves.exists(isSafe(king, _, sliderBlockers(king)))
    yield epSquare

  private def genNonKing(mask: Bitboard, moves: MoveList): Unit =
    genPawn(mask, moves)

    for
      from <- us() & this.knights
      to   <- Bitboard.knightAttacks(from) & mask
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

  private def genSafeKing(king: Square, mask: Bitboard, moves: MoveList): Unit =
    for to <- Bitboard.kingAttacks(king) & mask do
      if attacksTo(to, !this.turn).isEmpty then
        moves.push(ScoredMove(this, Role.KING, king, isOccupied(to), to))

  private def genEvasions(king: Square, checkers: Bitboard, moves: MoveList): Unit =
    val sliders  = checkers & (this.bishops ^ this.rooks ^ this.queens)
    var attacked = Bitboard.EMPTY
    for slider <- sliders do attacked |= Bitboard.ray(king, slider) ^ Bitboard.fromSquare(slider)

    genSafeKing(king, ~us() & ~attacked, moves)

    for checker <- checkers.singleSquare do genNonKing(Bitboard.between(king, checker) | checkers, moves)

  private def genPawn(mask: Bitboard, moves: MoveList): Unit =
    for
      from <- us() & this.pawns
      to   <- Bitboard.pawnAttacks(this.turn, from) & them() & mask
    do addPawnMoves(from, true, to, moves)

    val singleMoves = ~this.occupied & (us() & this.pawns).forward(this.turn)
    val doubleMoves =
      ~this.occupied & singleMoves.forward(this.turn) & Bitboard.RANKS(this.turn.fold(3, 4))

    for to <- singleMoves & mask do
      val from = to.forward(!this.turn)
      addPawnMoves(from, false, to, moves)

    for to <- doubleMoves & mask do
      val from = to.forward(!this.turn).forward(!this.turn)
      moves.push(ScoredMove(this, Role.PAWN, from, false, to))

  private def addPawnMoves(from: Square, capture: Boolean, to: Square, moves: MoveList): Unit =
    if to.rank == (!this.turn).backRank then
      moves.push(ScoredMove(this, Role.PAWN, from, capture, to, Some(Role.QUEEN)))
      moves.push(ScoredMove(this, Role.PAWN, from, capture, to, Some(Role.KNIGHT)))
      moves.push(ScoredMove(this, Role.PAWN, from, capture, to, Some(Role.ROOK)))
      moves.push(ScoredMove(this, Role.PAWN, from, capture, to, Some(Role.BISHOP)))
    else moves.push(ScoredMove(this, Role.PAWN, from, capture, to))

  private def genEnPassant(epSquare: Square, moves: MoveList): Unit =
    for pawn <- us() & this.pawns & Bitboard.pawnAttacks(!this.turn, epSquare) do
      moves.push(ScoredMove(this, Role.PAWN, pawn, true, epSquare))

  private def genCastling(king: Square, moves: MoveList): Unit =
    for rook <- this.castlingRights & Bitboard.RANKS(this.turn.backRank) do
      val path = Bitboard.between(king, rook)
      if (path & this.occupied).isEmpty then
        val kingTo   = (if rook < king then Square.C1 else Square.G1).withRankOf(king)
        val kingPath =
          Bitboard.between(king, kingTo) | Bitboard.fromSquare(kingTo) | Bitboard.fromSquare(king)
        val occupied = this.occupied ^ Bitboard.fromSquare(king)
        if kingPath.forall(attacksTo(_, !this.turn, occupied).isEmpty) then
          moves.push(ScoredMove(this, Role.KING, king, false, rook))

  private def isSafe(king: Square, move: ScoredMove, blockers: Bitboard): Boolean =
    move.moveType(this) match
      case MoveType.NORMAL =>
        !(us() & blockers).contains(move.from) || Bitboard.ray(move.from, move.to).contains(king)
      case MoveType.EN_PASSANT =>
        var occupied = this.occupied
        occupied ^= Bitboard.fromSquare(move.from)
        occupied ^= Bitboard.fromSquare(move.to.withRankOf(move.from))
        occupied |= Bitboard.fromSquare(move.to)
        (Bitboard.rookAttacks(king, occupied) & them() & (this.rooks ^ this.queens)).isEmpty &&
        (Bitboard.bishopAttacks(king, occupied) & them() & (this.bishops ^ this.queens)).isEmpty
      case MoveType.CASTLING => true
