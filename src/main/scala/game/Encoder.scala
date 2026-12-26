package org.lichess.compression.game

import org.lichess.compression.BitOps

object Encoder:

  private val moveList = new ThreadLocal[MoveList]:
    override def initialValue(): MoveList = MoveList()

  // Returns null if there are invalid or illegal moves.
  def encode(pgnMoves: Array[String]): Array[Byte] =
    val writer = BitOps.Writer()
    val board  = Board()
    val legals = moveList.get()

    // Returns false if the move is invalid or illegal.
    def encodeMove(pgnMove: String): Boolean =
      board.legalMoves(legals)
      val played =
        for
          san        <- San.parse(pgnMove)
          scoredMove <- findMove(san, board, legals)
          move       <- scoredMove.toMove(board)
        yield
          Huffman.write(legals.rank(scoredMove), writer)
          board.play(move)
      played.isDefined

    if pgnMoves.forall(encodeMove) then writer.toArray() else null
  end encode

  private def findMove(san: San, board: Board, legals: MoveList): Option[ScoredMove] = san match
    case San.Normal(role, from, to, promotion) =>
      val candidates = from & board.us() & board.byRole(role)
      legals.find(legal =>
        legal.to == to && legal.promotion == promotion && candidates.contains(legal.from)
      )
    case San.Castling(kingSide) =>
      legals.find(legal =>
        legal.moveType(board) == MoveType.CASTLING && (legal.from < legal.to) == kingSide
      )

  case class DecodeResult(
      pgnMoves: Array[String],
      board: Board,
      halfMoveClock: Int,
      positionHashes: Array[Byte],
      lastUci: String
  )

  def decode(input: Array[Byte], plies: Int): DecodeResult =
    val reader              = BitOps.Reader(input)
    val output              = Array.ofDim[String](plies)
    val board               = Board()
    val legals              = moveList.get()
    var lastMove            = Option.empty[Move]
    var lastZeroingPly      = -1
    var lastIrreversiblePly = -1
    val positionHashes      = Array.ofDim[Byte](3 * (plies + 1))
    setHash(positionHashes, -1, board.zobristHash())

    for i <- 0 to plies do
      if 0 < i || i < plies then board.legalMoves(legals)

      if 0 < i then if board.isCheck() then output(i - 1) += (if legals.isEmpty then "#" else "+")

      if i < plies then
        val rank = Huffman.read(reader)
        val move = legals
          .selectRank(rank)
          .flatMap(_.toMove(board))
          .getOrElse(throw IllegalArgumentException(s"no legal move with rank $rank"))
        output(i) = san(move, board, legals)
        board.play(move)

        if move.isZeroing then lastZeroingPly = i
        if move.isIrreversible then lastIrreversiblePly = i
        setHash(positionHashes, i, board.zobristHash())

        if i + 1 == plies then lastMove = Some(move)
    end for

    DecodeResult(
      output,
      board,
      plies - 1 - lastZeroingPly,
      positionHashes.slice(0, 3 * (plies - lastIrreversiblePly)),
      lastMove.map(_.uci()).orNull
    )
  end decode

  private def san(move: Move, board: Board, legals: MoveList): String = move.moveType match
    case MoveType.NORMAL | MoveType.EN_PASSANT =>
      val builder = StringBuilder(6)
      builder.append(move.role.symbol)

      if move.role != Role.PAWN then
        var file   = false
        var rank   = false
        var others = Bitboard.EMPTY

        val candidates = board.byRole(move.role) & ~Bitboard.fromSquare(move.from)
        for i <- 0 until legals.getSize() do
          val other = legals.get(i)
          if other.to == move.to && candidates.contains(other.from) then
            others |= Bitboard.fromSquare(other.from)

        if others.nonEmpty then
          if (others & Bitboard.RANKS(Square.rank(move.from))).nonEmpty then file = true
          if (others & Bitboard.FILES(Square.file(move.from))).nonEmpty then rank = true
          else file = true

        if file then builder.append((Square.file(move.from) + 'a').toChar)
        if rank then builder.append((Square.rank(move.from) + '1').toChar)
      else if move.capture then builder.append((Square.file(move.from) + 'a').toChar)

      if move.capture then builder.append('x')

      builder.append((Square.file(move.to) + 'a').toChar)
      builder.append((Square.rank(move.to) + '1').toChar)
      move.promotion.foreach(role => builder.append(s"=${role.symbol}"))

      builder.toString()

    case MoveType.CASTLING =>
      if move.from < move.to then "O-O" else "O-O-O"
  end san

  private def setHash(buffer: Array[Byte], ply: Int, hash: Int): Unit =
    val base = buffer.length - 3 * (ply + 1 + 1)
    buffer(base) = (hash >>> 16).toByte
    buffer(base + 1) = (hash >>> 8).toByte
    buffer(base + 2) = hash.toByte
end Encoder
