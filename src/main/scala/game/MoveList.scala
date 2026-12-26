package org.lichess.compression.game

final class MoveList(capacity: Int = 256):
  private final val buffer = Array.tabulate(capacity)(_ => Move())
  private final val scores = Array.ofDim[Int](capacity)
  private var size         = 0

  def clear(): Unit = size = 0

  def getSize(): Int = size

  def get(i: Int): Move =
    require(i < size)
    buffer(i)

  def isEmpty: Boolean = size == 0

  def pushNormal(board: Board, role: Role, from: Int, capture: Boolean, to: Int): Unit =
    buffer(size).set(board, Move.NORMAL, role, from, capture, to, null)
    finalizePush()

  def pushPromotion(board: Board, from: Int, capture: Boolean, to: Int, promotion: Role): Unit =
    buffer(size).set(board, Move.NORMAL, Role.PAWN, from, capture, to, promotion)
    finalizePush()

  def pushCastle(board: Board, king: Int, rook: Int): Unit =
    buffer(size).set(board, Move.CASTLING, Role.KING, king, false, rook, null)
    finalizePush()

  def pushEnPassant(board: Board, capturer: Int, to: Int): Unit =
    buffer(size).set(board, Move.EN_PASSANT, Role.PAWN, capturer, true, to, null)
    finalizePush()

  private def finalizePush(): Unit =
    scores(size) = buffer(size).score
    size += 1

  def find(predicate: Move => Boolean): Option[Move] =
    var i = 0
    while i < size do
      if predicate(buffer(i)) then return Some(buffer(i))
      i += 1
    None

  def exists(predicate: Move => Boolean): Boolean =
    buffer.view.take(size).exists(predicate)

  def rank(move: Move): Int =
    // The number of moves with a higher score, without branches.
    var rank = 0
    var i    = 0
    while i < size do
      rank += (move.score - scores(i)) >>> 31
      i += 1
    rank

  def retain(predicate: Move => Boolean): Unit =
    var i = 0
    while i < size do
      if predicate(buffer(i)) then i += 1
      else swapRemove(i)

  private def swapRemove(i: Int): Unit =
    size -= 1
    val tmp = buffer(i)
    buffer(i) = buffer(size)
    buffer(size) = tmp
    scores(i) = scores(size)

  def selectRank(rank: Int): Move =
    require(rank < size)
    // Repeatedly find the next lower score.
    var limit = Int.MaxValue
    var n     = 0
    while n <= rank do
      var best = 0
      var i    = 0
      while i < size do
        val score = scores(i)
        // Scores are positive. Zero unless score < limit.
        best = Math.max(best, score & ((score - limit) >> 31))
        i += 1
      limit = best
      n += 1
    var index = 0
    while scores(index) != limit do index += 1
    buffer(index)

  def pretty(): String =
    val builder = StringBuilder()
    for i <- 0 until size do
      val m = buffer(i)
      builder.append(s"${m.uci()} ")
    builder.toString()
