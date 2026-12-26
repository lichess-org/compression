package org.lichess.compression.game

import scala.annotation.tailrec
import scala.collection.mutable.HashSet

opaque type Bitboard = Long

object Bitboard:
  val EMPTY: Bitboard = 0L
  val ALL: Bitboard   = -1L

  def apply(value: Long): Bitboard = value

  def fromSquare(square: Square): Bitboard = 1L << square.value

  val RANKS: Array[Bitboard] = Array.tabulate(8)(i => 0xffL << (i * 8))
  val FILES: Array[Bitboard] = Array.tabulate(8)(i => 0x0101010101010101L << i)

  private val KNIGHT_DELTAS     = Array(17, 15, 10, 6, -17, -15, -10, -6)
  private val BISHOP_DELTAS     = Array(7, -7, 9, -9)
  private val ROOK_DELTAS       = Array(1, -1, 8, -8)
  private val KING_DELTAS       = Array(1, 7, 8, 9, -1, -7, -8, -9)
  private val WHITE_PAWN_DELTAS = Array(7, 9)
  private val BLACK_PAWN_DELTAS = Array(-7, -9)

  private val KNIGHT_ATTACKS: Array[Bitboard]     = Array.ofDim(64)
  private val KING_ATTACKS: Array[Bitboard]       = Array.ofDim(64)
  private val WHITE_PAWN_ATTACKS: Array[Bitboard] = Array.ofDim(64)
  private val BLACK_PAWN_ATTACKS: Array[Bitboard] = Array.ofDim(64)

  private val BETWEEN: Array[Array[Bitboard]] = Array.ofDim(64, 64)
  private val RAYS: Array[Array[Bitboard]]    = Array.ofDim(64, 64)

  private val ATTACKS: Array[Bitboard] = Array.ofDim(88772)

  private def slidingAttacks(square: Square, occupied: Bitboard, deltas: Array[Int]): Bitboard =
    def attackLoop(deltaIndex: Int, acc: Long): Long =
      if deltaIndex >= deltas.length then acc
      else
        @tailrec
        def deltaLoop(sq: Square, tempAcc: Long): Long =
          val newSq = sq.offset(deltas(deltaIndex))
          if newSq.value < 0 || newSq.value >= 64 || newSq.distance(sq) > 2 then
            attackLoop(deltaIndex + 1, tempAcc)
          else
            val newAcc = tempAcc | fromSquare(newSq)
            if occupied.contains(newSq) then attackLoop(deltaIndex + 1, newAcc)
            else deltaLoop(newSq, newAcc)
        deltaLoop(square, acc)
    attackLoop(0, 0L)

  private def initMagics(square: Square, magic: Magic, shift: Int, deltas: Array[Int]): Unit =
    @tailrec
    def updateAttacks(subset: Long): Unit =
      val attack = slidingAttacks(square, subset, deltas)
      val idx    = ((magic.factor * subset) >>> (64 - shift)).toInt + magic.offset
      assert(ATTACKS(idx) == 0 || ATTACKS(idx) == attack)
      ATTACKS(idx) = attack
      val nextSubset = (subset - magic.mask) & magic.mask
      if nextSubset != 0 then updateAttacks(nextSubset)

    updateAttacks(0L)

  for square <- Square.ALL do
    val i = square.value
    KNIGHT_ATTACKS(i) = slidingAttacks(square, ALL, KNIGHT_DELTAS)
    KING_ATTACKS(i) = slidingAttacks(square, ALL, KING_DELTAS)
    WHITE_PAWN_ATTACKS(i) = slidingAttacks(square, ALL, WHITE_PAWN_DELTAS)
    BLACK_PAWN_ATTACKS(i) = slidingAttacks(square, ALL, BLACK_PAWN_DELTAS)

    initMagics(square, Magic.ROOK(i), 12, ROOK_DELTAS)
    initMagics(square, Magic.BISHOP(i), 9, BISHOP_DELTAS)

  for
    a      <- Square.ALL
    b      <- Square.ALL
    deltas <- Array(ROOK_DELTAS, BISHOP_DELTAS)
    if slidingAttacks(a, EMPTY, deltas).contains(b)
  do
    BETWEEN(a.value)(b.value) =
      slidingAttacks(a, fromSquare(b), deltas) & slidingAttacks(b, fromSquare(a), deltas)
    RAYS(a.value)(b.value) = fromSquare(a) | fromSquare(b) |
      slidingAttacks(a, EMPTY, deltas) & slidingAttacks(b, EMPTY, deltas)

  // The squares strictly between a and b, if they are aligned.
  def between(a: Square, b: Square): Bitboard = BETWEEN(a.value)(b.value)

  // The entire line through a and b, if they are aligned.
  def ray(a: Square, b: Square): Bitboard = RAYS(a.value)(b.value)

  def knightAttacks(square: Square): Bitboard = KNIGHT_ATTACKS(square.value)

  def kingAttacks(square: Square): Bitboard = KING_ATTACKS(square.value)

  def bishopAttacks(square: Square, occupied: Bitboard): Bitboard =
    val magic = Magic.BISHOP(square.value)
    ATTACKS(((magic.factor * (occupied & magic.mask)) >>> (64 - 9)).toInt + magic.offset)

  def rookAttacks(square: Square, occupied: Bitboard): Bitboard =
    val magic = Magic.ROOK(square.value)
    ATTACKS(((magic.factor * (occupied & magic.mask)) >>> (64 - 12)).toInt + magic.offset)

  def queenAttacks(square: Square, occupied: Bitboard): Bitboard =
    bishopAttacks(square, occupied) ^ rookAttacks(square, occupied)

  def pawnAttacks(color: Color, square: Square): Bitboard =
    color.fold(WHITE_PAWN_ATTACKS, BLACK_PAWN_ATTACKS)(square.value)

  extension (b: Bitboard)
    def value: Long = b

    def &(other: Bitboard): Bitboard = b & other
    def |(other: Bitboard): Bitboard = b | other
    def ^(other: Bitboard): Bitboard = b ^ other
    def unary_~ : Bitboard           = ~b

    def pawnAttacks(color: Color): Bitboard =
      val west = b & ~FILES(0)
      val east = b & ~FILES(7)
      color.fold((west << 7) | (east << 9), (west >>> 9) | (east >>> 7))

    def forward(color: Color): Bitboard = color.fold(b << 8, b >>> 8)

    def isEmpty: Boolean = b == 0

    def nonEmpty: Boolean = b != 0

    def moreThanOne: Boolean = (b & (b - 1L)) != 0

    def contains(square: Square): Boolean = (b & fromSquare(square)) != 0

    def first: Option[Square] = Option.when(b != 0)(Square(java.lang.Long.numberOfTrailingZeros(b)))

    // The only square, if there is exactly one.
    def singleSquare: Option[Square] = if b.moreThanOne then None else b.first

    inline def foreach(inline f: Square => Unit): Unit =
      var remaining = b.value
      while remaining != 0 do
        f(Square(java.lang.Long.numberOfTrailingZeros(remaining)))
        remaining &= remaining - 1L

    inline def forall(inline predicate: Square => Boolean): Boolean =
      var remaining = b.value
      while remaining != 0 && predicate(Square(java.lang.Long.numberOfTrailingZeros(remaining))) do
        remaining &= remaining - 1L
      remaining == 0

    def squareSet: Set[Square] =
      val set = HashSet[Square]()
      b.foreach(set.add(_))
      set.toSet
