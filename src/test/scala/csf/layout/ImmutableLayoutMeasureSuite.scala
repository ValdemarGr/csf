package csf.layout

class ImmutableLayoutMeasureSuite extends munit.FunSuite {
  import ImmutableLayoutMeasure.*

  private enum Fragment {
    case Text(value: String)
    case Line
    case Concat(left: Fragment, right: Fragment)
    case Nest(amount: Int, child: Fragment)
    case Align(child: Fragment)
  }

  private def measure(fragment: Fragment): ImmutableLayoutMeasure = fragment match {
    case Fragment.Text(value) => text(value)
    case Fragment.Line => line
    case Fragment.Concat(left, right) => measure(left) + measure(right)
    case Fragment.Nest(amount, child) => measure(child).nested(amount)
    case Fragment.Align(child) => measure(child).aligned
  }

  private def check(fragment: Fragment, start: Int, indent: Int, occupied: Boolean): Unit = {
    val output = new StringBuilder
    var pending = if (occupied) 0 else start
    if (occupied) output.append("x" * start)

    def render(part: Fragment, currentIndent: Int): Unit = part match {
      case Fragment.Text(value) if value.nonEmpty =>
        if (value.head != '\n') output.append(" " * pending)
        pending = 0
        output.append(value)
      case Fragment.Text(_) => ()
      case Fragment.Line =>
        output.append('\n')
        pending = currentIndent
      case Fragment.Concat(left, right) =>
        render(left, currentIndent)
        render(right, currentIndent)
      case Fragment.Nest(amount, child) => render(child, currentIndent + amount)
      case Fragment.Align(child) =>
        render(child, output.length - output.lastIndexOf('\n') - 1 + pending)
    }

    render(fragment, indent)
    val lines = output.result().split("\n", -1)
    val measured = measure(fragment)
    assertEquals(measured.lines, lines.length - 1)
    assertEquals(measured.maxColumn(start, indent, occupied), lines.iterator.map(_.length).max)
    assertEquals(measured.endColumn(start, indent), lines.last.length + pending)
    assertEquals(measured.endOccupied(occupied), lines.last.nonEmpty)
  }

  test("cached measurements agree with rendering under composition, nesting and alignment") {
    import Fragment.*
    val random = new scala.util.Random(42L)
    val strings = Vector("", "abc", "\n", " \n x\n", "α😀 \r\nabc", "\n\n  x")

    def generate(depth: Int): Fragment =
      random.nextInt(if (depth == 0) 2 else 5) match {
        case 0 => Text(strings(random.nextInt(strings.length)))
        case 1 => Line
        case 2 => Concat(generate(depth - 1), generate(depth - 1))
        case 3 => Nest(random.nextInt(8), generate(depth - 1))
        case _ => Align(generate(depth - 1))
      }

    for (_ <- 0 until 500) {
      val a = generate(4)
      val b = generate(4)
      val c = generate(4)
      assertEquals((measure(a) + measure(b)) + measure(c), measure(a) + (measure(b) + measure(c)))
      val indent = random.nextInt(12)
      check(Concat(a, Concat(b, c)), random.nextInt(15) + 1, indent, occupied = true)
      check(Concat(a, Concat(b, c)), random.nextInt(15), indent, occupied = false)
    }
  }
}
