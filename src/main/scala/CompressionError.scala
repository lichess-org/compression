package org.lichess.compression

final class CompressionError private[compression] (val message: String):
  override def toString: String = message
