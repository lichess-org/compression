package org.lichess.compression.game

enum MoveType:
  case NORMAL, EN_PASSANT, CASTLING

final class Move(
    val moveType: MoveType,
    val role: Role,
    val from: Square,
    val capture: Boolean,
    val to: Square,
    val promotion: Option[Role]
):

  def uci(): String =
    val toSquare =
      if moveType == MoveType.CASTLING then (if to < from then Square.C1 else Square.G1).withRankOf(from)
      else to
    val builder = StringBuilder(if promotion.isEmpty then 4 else 5)
    builder.append(from.fileChar)
    builder.append(from.rankChar)
    builder.append(toSquare.fileChar)
    builder.append(toSquare.rankChar)
    promotion.foreach(role => builder.append(role.symbol.toLowerCase))
    builder.toString

  def isZeroing: Boolean = capture || role == Role.PAWN

  def isIrreversible: Boolean = isZeroing || moveType == MoveType.CASTLING
