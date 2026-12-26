package org.lichess.compression.game

enum MoveType:
  case NORMAL, EN_PASSANT, CASTLING

final class Move(
    val moveType: MoveType,
    val role: Role,
    val from: Int,
    val capture: Boolean,
    val to: Int,
    val promotion: Role
):

  def uci(): String =
    val toSquare =
      if moveType == MoveType.CASTLING then Square.combine(if to < from then Square.C1 else Square.G1, from)
      else to
    val builder = StringBuilder(if this.promotion == null then 4 else 5)
    builder.append((Square.file(from) + 'a').toChar)
    builder.append((Square.rank(from) + '1').toChar)
    builder.append((Square.file(toSquare) + 'a').toChar)
    builder.append((Square.rank(toSquare) + '1').toChar)
    if this.promotion != null then builder.append(this.promotion.symbol.toLowerCase)
    builder.toString

  def isZeroing: Boolean = capture || role == Role.PAWN

  def isIrreversible: Boolean = isZeroing || moveType == MoveType.CASTLING
