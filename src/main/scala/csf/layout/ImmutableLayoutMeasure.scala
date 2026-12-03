package csf.layout

private[csf] final case class ImmutableLayoutMeasure private (
    firstWidth: Int,
    lines: Int,
    lastColumn: Int,
    lastAnchor: ImmutableLayoutMeasure.Anchor,
    lastOccupied: Boolean,
    relativeMaximum: Int,
    absoluteMaximum: Int,
    startMaximum: Int,
) {
  import ImmutableLayoutMeasure.{Anchor, Unoccupied, shiftMaximum}

  // Columns after the first line are offsets from zero, the indent, or the entry cursor.
  import Anchor.*

  def +(right: ImmutableLayoutMeasure): ImmutableLayoutMeasure = {
    if (lines == 0) {
      if (firstWidth == 0) right
      else if (right.lines == 0 && right.firstWidth == 0) this
      else right.copy(
        firstWidth = firstWidth + right.firstWidth,
        lastColumn = if (right.lastAnchor == Start) firstWidth + right.lastColumn else right.lastColumn,
        startMaximum = shiftMaximum(right.startMaximum, firstWidth),
      )
    } else if (right.lines == 0 && right.firstWidth == 0) this
    else {
      val joinedColumn = lastColumn + right.firstWidth
      val joinedOccupied = lastOccupied || right.firstWidth != 0
      val joinedMaximum = if (joinedOccupied) joinedColumn else Unoccupied
      val anchoredMaximum = joinedMaximum.max(shiftMaximum(right.startMaximum, lastColumn))
      val relative = relativeMaximum.max(right.relativeMaximum)
        .max(if (lastAnchor == Indent) anchoredMaximum else Unoccupied)
      val absolute = absoluteMaximum.max(right.absoluteMaximum)
        .max(if (lastAnchor == Absolute) anchoredMaximum else Unoccupied)
      val start = startMaximum.max(if (lastAnchor == Start) anchoredMaximum else Unoccupied)

      if (right.lines == 0)
        copy(lastColumn = joinedColumn, lastOccupied = joinedOccupied,
          relativeMaximum = relative, absoluteMaximum = absolute, startMaximum = start)
      else
        right.copy(firstWidth = firstWidth, lines = lines + right.lines,
          lastColumn = if (right.lastAnchor == Start) lastColumn + right.lastColumn else right.lastColumn,
          lastAnchor = if (right.lastAnchor == Start) lastAnchor else right.lastAnchor,
          relativeMaximum = relative, absoluteMaximum = absolute, startMaximum = start)
    }
  }

  def nested(amount: Int): ImmutableLayoutMeasure =
    if (amount == 0 || (lastAnchor != Indent && relativeMaximum == Unoccupied)) this
    else copy(
      lastColumn = if (lastAnchor == Indent) lastColumn + amount else lastColumn,
      relativeMaximum = shiftMaximum(relativeMaximum, amount),
    )

  def aligned: ImmutableLayoutMeasure =
    if (lastAnchor != Indent && relativeMaximum == Unoccupied) this
    else copy(
      lastAnchor = if (lastAnchor == Indent) Start else lastAnchor,
      relativeMaximum = Unoccupied,
      startMaximum = startMaximum.max(relativeMaximum),
    )

  // The cursor includes pending indentation. Only lines with text count toward the maximum.
  def endColumn(start: Int, indent: Int): Int =
    if (lines == 0) start + firstWidth
    else lastAnchor match {
      case Absolute => lastColumn
      case Indent => indent + lastColumn
      case Start => start + lastColumn
    }

  def endOccupied(occupied: Boolean): Boolean =
    if (lines == 0) occupied || firstWidth != 0 else lastOccupied

  def maxColumn(start: Int, indent: Int, occupied: Boolean = true): Int = {
    val first = if (occupied || firstWidth != 0) start + firstWidth else 0
    first.max(absoluteMaximum).max(shiftMaximum(relativeMaximum, indent))
      .max(shiftMaximum(startMaximum, start))
  }
}

private[csf] object ImmutableLayoutMeasure {
  enum Anchor {
    case Absolute, Indent, Start
  }
  import Anchor.*

  private val Unoccupied = Int.MinValue
  private def shiftMaximum(maximum: Int, amount: Int): Int =
    if (maximum == Unoccupied) Unoccupied else maximum + amount

  val empty: ImmutableLayoutMeasure = singleLine(0)
  val line: ImmutableLayoutMeasure =
    ImmutableLayoutMeasure(0, 1, 0, Indent, lastOccupied = false, Unoccupied, 0, Unoccupied)

  private def singleLine(width: Int): ImmutableLayoutMeasure =
    ImmutableLayoutMeasure(width, 0, 0, Absolute, lastOccupied = false, Unoccupied, 0, Unoccupied)

  def text(value: String): ImmutableLayoutMeasure = {
    if (value.isEmpty) return empty
    val first = value.indexOf('\n')
    if (first < 0) return singleLine(value.length)
    var lines = 1
    var maximum = 0
    var start = first + 1
    var next = value.indexOf('\n', start)
    while (next >= 0) {
      maximum = maximum.max(next - start)
      lines += 1
      start = next + 1
      next = value.indexOf('\n', start)
    }
    val last = value.length - start
    ImmutableLayoutMeasure(first, lines, last, Absolute,
      lastOccupied = last != 0, Unoccupied, maximum.max(last), Unoccupied)
  }
}
