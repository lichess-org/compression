package org.lichess.compression.game

final class MoveList(capacity: Int = 256):
  private val scores = new Array[Int](capacity)
  private var size   = 0

  def clear(): Unit = size = 0

  def getSize(): Int = size

  def isEmpty: Boolean = size == 0

  def foreach(f: ScoredMove => Unit): Unit =
    var i = 0
    while i < size do
      f(ScoredMove.fromScore(scores(i)))
      i += 1

  def push(move: ScoredMove): Unit =
    scores(size) = move.score
    size += 1

  def find(predicate: ScoredMove => Boolean): Option[ScoredMove] =
    var i = 0
    while i < size do
      val move = ScoredMove.fromScore(scores(i))
      if predicate(move) then return Some(move)
      i += 1
    None

  def exists(predicate: ScoredMove => Boolean): Boolean =
    find(predicate).isDefined

  def retain(predicate: ScoredMove => Boolean): Unit =
    var retained = 0
    var i        = 0
    while i < size do
      val score = scores(i)
      if predicate(ScoredMove.fromScore(score)) then
        scores(retained) = score
        retained += 1
      i += 1
    size = retained

  def rank(move: ScoredMove): Int =
    // The number of moves with a higher score, without branches.
    var rank = 0
    var i    = 0
    while i < size do
      rank += (move.score - scores(i)) >>> 31
      i += 1
    rank

  def selectRank(rank: Int): Option[ScoredMove] =
    if rank >= size then None
    else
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
      Some(ScoredMove.fromScore(limit))
