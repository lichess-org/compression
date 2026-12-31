package org.lichess.compression.game

import org.lichess.compression.{ BitOps, CompressionError }

object Encoder:

  def encode(pgnMoves: Array[String]): Either[CompressionError, Array[Byte]] =
    val writer = BitOps.Writer()
    val board  = Board()

    // Returns false if the move is invalid, illegal or ambiguous.
    def encodeMove(pgnMove: String): Boolean =
      val legals = board.legalMoves()
      val played =
        for
          san        <- San.parse(pgnMove)
          scoredMove <- findMove(san, board, legals)
          move       <- scoredMove.toMove(board)
        yield
          Huffman.write(legals.rank(scoredMove), writer)
          board.play(move)
      played.isDefined

    pgnMoves.indexWhere(!encodeMove(_)) match
      case -1  => Right(writer.toArray())
      case ply =>
        Left(CompressionError(s"invalid, illegal or ambiguous move at ply ${ply + 1}: ${pgnMoves(ply)}"))
  end encode

  private def findMove(san: San, board: Board, legals: MoveList): Option[ScoredMove] = san match
    case San.Normal(role, from, to, promotion) =>
      val candidates = from & board.us() & board.byRole(role)
      legals.findSingle(legal =>
        legal.to == to && legal.promotion == promotion && candidates.contains(legal.from)
      )
    case San.Castling(kingSide) =>
      legals.findSingle(legal =>
        legal.moveType(board) == MoveType.CASTLING && (legal.from < legal.to) == kingSide
      )

  case class DecodeResult(
      pgnMoves: Array[String],
      board: Board,
      halfMoveClock: Int,
      positionHashes: Array[Byte],
      lastUci: Option[String]
  )

  def decode(input: Array[Byte], plies: Int): Either[CompressionError, DecodeResult] =
    // Each move takes at least one bit. Check before allocating.
    if plies < 0 || plies > 8L * input.length then
      Left(CompressionError(s"invalid number of plies for ${input.length} bytes: $plies"))
    else decodeMoves(input, plies)

  private def decodeMoves(input: Array[Byte], plies: Int): Either[CompressionError, DecodeResult] =
    val reader              = BitOps.Reader(input)
    val output              = Array.ofDim[String](plies)
    val board               = Board()
    var legals              = board.legalMoves()
    var lastMove            = Option.empty[Move]
    var lastZeroingPly      = -1
    var lastIrreversiblePly = -1
    val positionHashes      = Array.ofDim[Byte](HashSize * (plies + 1))

    def playMove(ply: Int, move: Move): Unit =
      output(ply) = san(move, board, legals)
      board.play(move)
      legals = board.legalMoves()
      if legals.checkers.nonEmpty then output(ply) += (if legals.isEmpty then "#" else "+")

      if move.isZeroing then lastZeroingPly = ply
      if move.isIrreversible then lastIrreversiblePly = ply
      setHash(positionHashes, ply, board.zobristHash())
      if ply + 1 == plies then lastMove = Some(move)

    def decodeMove(ply: Int): Either[CompressionError, Move] =
      for
        rank <- Huffman.read(reader).toRight(CompressionError(s"unexpected end of input at ply ${ply + 1}"))
        move <- legals
          .selectRank(rank)
          .flatMap(_.toMove(board))
          .toRight(CompressionError(s"no legal move with rank $rank at ply ${ply + 1}"))
      yield move

    var error = Option.empty[CompressionError]
    var ply   = 0
    setHash(positionHashes, -1, board.zobristHash())

    while ply < plies && error.isEmpty do
      decodeMove(ply) match
        case Left(e)     => error = Some(e)
        case Right(move) => playMove(ply, move)
      ply += 1

    error.toLeft(
      DecodeResult(
        output,
        board,
        plies - 1 - lastZeroingPly,
        positionHashes.slice(0, HashSize * (plies - lastIrreversiblePly)),
        lastMove.map(_.uci())
      )
    )
  end decodeMoves

  private def san(move: Move, board: Board, legals: MoveList): String = move.moveType match
    case MoveType.NORMAL | MoveType.EN_PASSANT =>
      val builder = StringBuilder(6)
      builder.append(move.role.symbol)

      if move.role != Role.PAWN then
        var file   = false
        var rank   = false
        var others = Bitboard.EMPTY

        val candidates = board.byRole(move.role) & ~Bitboard.fromSquare(move.from)
        for other <- legals do
          if other.to == move.to && candidates.contains(other.from) then
            others |= Bitboard.fromSquare(other.from)

        if others.nonEmpty then
          if (others & Bitboard.RANKS(move.from.rank)).nonEmpty then file = true
          if (others & Bitboard.FILES(move.from.file)).nonEmpty then rank = true
          else file = true

        if file then builder.append(move.from.fileChar)
        if rank then builder.append(move.from.rankChar)
      else if move.capture then builder.append(move.from.fileChar)

      if move.capture then builder.append('x')

      builder.append(move.to.fileChar)
      builder.append(move.to.rankChar)
      move.promotion.foreach(role => builder.append(s"=${role.symbol}"))

      builder.toString()

    case MoveType.CASTLING =>
      if move.from < move.to then "O-O" else "O-O-O"
  end san

  private val HashSize = 4

  private def setHash(buffer: Array[Byte], ply: Int, hash: Int): Unit =
    val base = buffer.length - HashSize * (ply + 1 + 1)
    buffer(base) = (hash >>> 24).toByte
    buffer(base + 1) = (hash >>> 16).toByte
    buffer(base + 2) = (hash >>> 8).toByte
    buffer(base + 3) = hash.toByte
end Encoder
