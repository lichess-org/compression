package org.lichess.compression.game

import scala.annotation.tailrec
import scala.collection.mutable.HashSet

opaque type Bitboard = Long

object Bitboard:
  val EMPTY: Bitboard = 0L
  val ALL: Bitboard   = -1L

  def apply(value: Long): Bitboard = value

  def fromSquare(square: Int): Bitboard = 1L << square

  val RANKS: Array[Bitboard] = Array.tabulate(8)(i => 0xffL << (i * 8))
  val FILES: Array[Bitboard] = Array.tabulate(8)(i => 0x0101010101010101L << i)

  private val KNIGHT_DELTAS     = Array(17, 15, 10, 6, -17, -15, -10, -6)
  private val BISHOP_DELTAS     = Array(7, -7, 9, -9)
  private val ROOK_DELTAS       = Array(1, -1, 8, -8)
  private val KING_DELTAS       = Array(1, 7, 8, 9, -1, -7, -8, -9)
  private val WHITE_PAWN_DELTAS = Array(7, 9)
  private val BLACK_PAWN_DELTAS = Array(-7, -9)

  val KNIGHT_ATTACKS: Array[Bitboard]     = Array.ofDim(64)
  val KING_ATTACKS: Array[Bitboard]       = Array.ofDim(64)
  val WHITE_PAWN_ATTACKS: Array[Bitboard] = Array.ofDim(64)
  val BLACK_PAWN_ATTACKS: Array[Bitboard] = Array.ofDim(64)

  val BETWEEN: Array[Array[Bitboard]] = Array.ofDim(64, 64)
  val RAYS: Array[Array[Bitboard]]    = Array.ofDim(64, 64)

  private val ATTACKS: Array[Bitboard] = Array.ofDim(88772)

  def slidingAttacks(square: Int, occupied: Bitboard, deltas: Array[Int]): Bitboard =
    def attackLoop(deltaIndex: Int, acc: Long): Long =
      if deltaIndex >= deltas.length then acc
      else
        @tailrec
        def deltaLoop(sq: Int, tempAcc: Long): Long =
          val newSq = sq + deltas(deltaIndex)
          if newSq < 0 || newSq >= 64 || Square.distance(newSq, sq) > 2 then
            attackLoop(deltaIndex + 1, tempAcc)
          else
            val newAcc = tempAcc | (1L << newSq)
            if occupied.contains(newSq) then attackLoop(deltaIndex + 1, newAcc)
            else deltaLoop(newSq, newAcc)
        deltaLoop(square, acc)
    attackLoop(0, 0L)

  private def initMagics(square: Int, magic: Magic, shift: Int, deltas: Array[Int]): Unit =
    @tailrec
    def updateAttacks(subset: Long): Unit =
      val attack = slidingAttacks(square, subset, deltas)
      val idx    = ((magic.factor * subset) >>> (64 - shift)).toInt + magic.offset
      assert(ATTACKS(idx) == 0 || ATTACKS(idx) == attack)
      ATTACKS(idx) = attack
      val nextSubset = (subset - magic.mask) & magic.mask
      if nextSubset != 0 then updateAttacks(nextSubset)

    updateAttacks(0L)

  for i <- 0 until 64
  do
    KNIGHT_ATTACKS(i) = slidingAttacks(i, Bitboard.ALL, KNIGHT_DELTAS)
    KING_ATTACKS(i) = slidingAttacks(i, Bitboard.ALL, KING_DELTAS)
    WHITE_PAWN_ATTACKS(i) = slidingAttacks(i, Bitboard.ALL, WHITE_PAWN_DELTAS)
    BLACK_PAWN_ATTACKS(i) = slidingAttacks(i, Bitboard.ALL, BLACK_PAWN_DELTAS)

    initMagics(i, Magic.ROOK(i), 12, ROOK_DELTAS)
    initMagics(i, Magic.BISHOP(i), 9, BISHOP_DELTAS)

  for
    a <- 0 until 64
    b <- 0 until 64
  do
    if slidingAttacks(a, 0, ROOK_DELTAS).contains(b) then
      BETWEEN(a)(b) = slidingAttacks(a, 1L << b, ROOK_DELTAS) &
        slidingAttacks(b, 1L << a, ROOK_DELTAS)
      RAYS(a)(b) = (1L << a) | (1L << b) |
        slidingAttacks(a, 0, ROOK_DELTAS) &
        slidingAttacks(b, 0, ROOK_DELTAS)
    else if slidingAttacks(a, 0, BISHOP_DELTAS).contains(b) then
      BETWEEN(a)(b) = slidingAttacks(a, 1L << b, BISHOP_DELTAS) &
        slidingAttacks(b, 1L << a, BISHOP_DELTAS)
      RAYS(a)(b) = (1L << a) | (1L << b) |
        slidingAttacks(a, 0, BISHOP_DELTAS) &
        slidingAttacks(b, 0, BISHOP_DELTAS)

  def bishopAttacks(square: Int, occupied: Bitboard): Bitboard =
    val magic = Magic.BISHOP(square)
    ATTACKS(((magic.factor * (occupied & magic.mask)) >>> (64 - 9)).toInt + magic.offset)

  def rookAttacks(square: Int, occupied: Bitboard): Bitboard =
    val magic = Magic.ROOK(square)
    ATTACKS(((magic.factor * (occupied & magic.mask)) >>> (64 - 12)).toInt + magic.offset)

  def queenAttacks(square: Int, occupied: Bitboard): Bitboard =
    bishopAttacks(square, occupied) ^ rookAttacks(square, occupied)

  def pawnAttacks(white: Boolean, square: Int): Bitboard =
    if white then WHITE_PAWN_ATTACKS(square) else BLACK_PAWN_ATTACKS(square)

  extension (b: Bitboard)
    def value: Long = b

    def &(other: Bitboard): Bitboard = b & other
    def |(other: Bitboard): Bitboard = b | other
    def ^(other: Bitboard): Bitboard = b ^ other
    def unary_~ : Bitboard           = ~b
    def <<(shift: Int): Bitboard     = b << shift
    def >>>(shift: Int): Bitboard    = b >>> shift

    def isEmpty: Boolean = b == 0

    def nonEmpty: Boolean = b != 0

    def moreThanOne: Boolean = (b & (b - 1L)) != 0

    def contains(square: Int): Boolean = (b & (1L << square)) != 0

    def lsb: Int =
      assert(b != 0)
      java.lang.Long.numberOfTrailingZeros(b)

    def msb: Int =
      assert(b != 0)
      63 - java.lang.Long.numberOfLeadingZeros(b)

    def withoutLsb: Bitboard = b & (b - 1L)

    inline def foreach(inline f: Int => Unit): Unit =
      var remaining = b
      while remaining.nonEmpty do
        f(remaining.lsb)
        remaining = remaining.withoutLsb

    inline def forall(inline predicate: Int => Boolean): Boolean =
      var remaining = b
      while remaining.nonEmpty && predicate(remaining.lsb) do remaining = remaining.withoutLsb
      remaining.isEmpty

    def squareSet: Set[Int] =
      val set = HashSet[Int]()
      b.foreach(set.add(_))
      set.toSet
