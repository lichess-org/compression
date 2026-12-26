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

  private[game] def sliderBlockers(king: Square): Bitboard =
    val snipers = them() & (
      Bitboard.rookAttacks(king, Bitboard.EMPTY) & (this.rooks ^ this.queens) |
        Bitboard.bishopAttacks(king, Bitboard.EMPTY) & (this.bishops ^ this.queens)
    )

    var blockers = Bitboard.EMPTY
    for sniper <- snipers do
      val between = Bitboard.between(king, sniper) & this.occupied
      if !between.moreThanOne then blockers |= between
    blockers

  private[game] def attacksTo(sq: Square, attacker: Color): Bitboard =
    attacksTo(sq, attacker, this.occupied)

  private[game] def attacksTo(sq: Square, attacker: Color, occupied: Bitboard): Bitboard =
    byColor(attacker) & (
      Bitboard.rookAttacks(sq, occupied) & (this.rooks ^ this.queens) |
        Bitboard.bishopAttacks(sq, occupied) & (this.bishops ^ this.queens) |
        Bitboard.knightAttacks(sq) & this.knights |
        Bitboard.kingAttacks(sq) & this.kings |
        Bitboard.pawnAttacks(!attacker, sq) & this.pawns
    )

  // Returns the pieces giving check.
  def legalMoves(moves: MoveList): Bitboard =
    moves.clear()
    getKing(this.turn) match
      case None       => Bitboard.EMPTY
      case Some(king) => MoveGenerator(this, king, moves).generate()

  def legalEnPassant(): Option[Square] =
    for
      epSquare <- this.epSquare
      king     <- getKing(this.turn)
      if !enPassantCapturers(epSquare).forall(!isSafeEnPassant(king, _, epSquare))
    yield epSquare

  private[game] def enPassantCapturers(epSquare: Square): Bitboard =
    us() & this.pawns & Bitboard.pawnAttacks(!this.turn, epSquare)

  private[game] def isSafeEnPassant(king: Square, from: Square, to: Square): Boolean =
    val captured = to.withRankOf(from)
    val occupied =
      this.occupied ^ Bitboard.fromSquare(from) ^ Bitboard.fromSquare(captured) | Bitboard.fromSquare(to)
    (Bitboard.rookAttacks(king, occupied) & them() & (this.rooks ^ this.queens)).isEmpty &&
    (Bitboard.bishopAttacks(king, occupied) & them() & (this.bishops ^ this.queens)).isEmpty
