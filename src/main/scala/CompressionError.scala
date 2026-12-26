package org.lichess.compression

// Deliberately exposes only a message, so that details can be added later.
final class CompressionError private[compression] (val message: String):
  override def toString: String = message
