package ironmcp
package transport

import fs2.{Chunk, Pipe, Pull, Stream}

import java.nio.charset.StandardCharsets.UTF_8
import scala.annotation.tailrec

/** One line of newline-delimited JSON-RPC, or the mark of a line that was
  * longer than the transport accepts.
  */
private[ironmcp] enum Line:
  case Text(value: String)
  case Oversized

private[ironmcp] object Line:

  private val Newline: Byte = '\n'.toByte
  private val Return: Byte  = '\r'.toByte

  /** Splits bytes into UTF-8 lines on `\n` (a `\r` before it is dropped, and a
    * byte-order mark before the first line, as `text.utf8.decode` does), never
    * holding more than `maxBytes` of one line: fs2's `text.lines` buffers a line
    * however long it grows, so a peer that never sends a newline could fill the
    * heap. The bytes of a longer line are discarded as they arrive, up to its
    * newline, and it comes out as [[Line.Oversized]].
    */
  def split[F[_]](maxBytes: Int): Pipe[F, Byte, Line] =
    def text(bytes: Chunk[Byte]): Line =
      val raw    = bytes.toArray
      val length = if raw.lastOption.contains(Return) then raw.length - 1 else raw.length
      Line.Text(String(raw, 0, length, UTF_8))

    // `line` is what has arrived of the current line; `over`, that it is already too long (and `line` empty).
    @tailrec def cut(chunk: Chunk[Byte], line: Chunk[Byte], over: Boolean, done: Vector[Line]): (Chunk[Byte], Boolean, Vector[Line]) =
      chunk.indexWhere(_ == Newline) match
        case None =>
          val tooLong = over || line.size + chunk.size > maxBytes
          (if tooLong then Chunk.empty else line ++ chunk, tooLong, done)
        case Some(end) =>
          val head = chunk.take(end)
          val next = if over || line.size + head.size > maxBytes then Line.Oversized else text(line ++ head)
          cut(chunk.drop(end + 1), Chunk.empty, false, done :+ next)

    def go(in: Stream[F, Byte], line: Chunk[Byte], over: Boolean): Pull[F, Line, Unit] =
      in.pull.uncons.flatMap {
        case Some((chunk, rest)) =>
          val (left, tooLong, lines) = cut(chunk, line, over, Vector.empty)
          Pull.output(Chunk.from(lines)) >> go(rest, left, tooLong)
        case None if over         => Pull.output1(Line.Oversized)
        case None if line.isEmpty => Pull.done
        case None                 => Pull.output1(text(line))
      }

    in =>
      go(in, Chunk.empty, false).stream.zipWithIndex.map {
        case (Line.Text(first), 0L) => Line.Text(first.stripPrefix("\uFEFF"))
        case (line, _)              => line
      }
