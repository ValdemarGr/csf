package csf.layout

import ImmutablePrettyPrinter.*
import ImmutablePrettyPrinter.{Layout as L}
import Layout.*

class ImmutablePrettyPrinterSuite extends munit.FunSuite {
  test("layout builders compose soft breaks, hard lines, and verbatim text") {
    val arguments = L.intercalate(L.comma + L.line, Iterator(L.text("a"), L.text("b")))
    val call = L.cat(List(L.char('('), (L.lineBreak + arguments).hardIndent(2), L.lineBreak, L.char(')')))
    val compiled = compile(L.stack(List(Group(call), L.spread(List(L.text("x"), L.text("y\n z"))))))

    assertEquals(render(compiled, 80), "(a, b)\nx y\n z")
    assertEquals(render(compiled, 4), "(\n  a,\n  b\n)\nx y\n z")
  }

  test("untagged lines share tier zero with explicit zero across hard lines") {
    val layout = Group(Text("aaaaaa") + SoftLine() + Text("bbbbbb") + HardLine + Text("c") +
      SoftLine().prio(0) + Text("d"))
    val compiled = compile(layout)

    assertEquals(solve(compiled, 10), Result("aaaaaa\nbbbbbb\nc\nd", 6, 1, 1))
    assertEquals(solve(compiled, 20), Result("aaaaaa bbbbbb\nc d", 13, 0, 0))
  }

  test("a later tier break can expose overflow at an earlier indent site") {
    val earlier = (Text("x") + HardLine + Text("aa") + SoftLine().prio(1) + Text("bb")).indent(2)
    val later = HardLine + Text("aaaa") + SoftLine() + Text("bbbb")
    val compiled = compile(Group(earlier + later))

    assertEquals(solve(compiled, 6), Result("x\n  aa\n  bb\naaaa\nbbbb", 4, 2, 2))
  }

  test("deeply nested groups compile and solve on the heap") {
    val leaf = Text("a") + SoftLine() + Text("b")
    val nested = (0 until 8192).foldLeft(leaf)((body, _) => Group(Concat(Vector(body, L.empty))))

    assert(nested.nonEmpty)
    assertEquals(solve(compile(nested), 1), Result("a\nb", 1, 1, 1))
  }

  test("an annotation on concatenation assigns all its lines to one atomic tier") {
    val annotated = Group(Text("aaaa") + (SoftLine() + Text("bbbb") + SoftLine() + Text("cccc")).prio(2))
    val distributed = Group(Text("aaaa") + SoftLine().prio(2) + Text("bbbb") + SoftLine().prio(2) + Text("cccc"))

    assertEquals(solve(compile(annotated), 9), Result("aaaa\nbbbb\ncccc", 4, 1, 1))
    for (width <- Vector(9, 14)) {
      assertEquals(solve(compile(annotated), width), solve(compile(distributed), width))
    }
  }

  test("a child group keeps its own tier while its annotation ranks the parent attempt") {
    val child = Group(Text("bbbb") + SoftLine().prio(0) + Text("cccc") + SoftLine().prio(1) + Text("dddd"))
    val layout = Group(Text("a") + SoftLine().prio(1) + child.prio(2))

    assertEquals(solve(compile(layout), 11), Result("a bbbb cccc\ndddd", 11, 1, 1))
  }

  test("a child priority stays inside its group") {
    val child = (L.text("cd") + L.line.prio(99) + L.text("ef")).grouped.prio(3)
    val layout = (L.text("ab") + L.line.prio(4) + child).grouped

    assertEquals(solve(compile(layout), 5), Result("ab\ncd ef", 5, 1, 1))
  }

  test("reused groups get independent tiers") {
    val block = Group(Text("aaaa") + SoftLine() + Text("bbbb"))
    val layout = Group(Text("x ") + block + HardLine + block)

    assertEquals(solve(compile(layout), 9), Result("x aaaa\nbbbb\naaaa bbbb", 9, 1, 1))
  }

  test("a higher tier precedes tier zero and unrelated overflow does not veto a trial") {
    val preferred = 1
    val layout = Group(
      Text("ab") + SoftLine().prio(preferred) + Text("cd") + SoftLine() + Text("ef") + HardLine + Text("unbreakable"),
      rollback = Set(preferred),
    )

    assertEquals(solve(compile(layout), 5), Result("ab\ncd ef\nunbreakable", 11, 1, 1))
  }

  test("untagged lines break together in one group") {
    val layout = Group(Text("ab") + SoftLine() + Text("cd") + SoftLine() + Text("ef") + SoftLine() + Text("gh"))

    assertEquals(solve(compile(layout), 5), Result("ab\ncd\nef\ngh", 2, 1, 1))
  }

  test("either tier breaks a shared line once") {
    val low = 1
    val high = 2
    val layout = (
      L.text("abcd") + L.line.prio(low) + L.text("cd") + L.lineBreakOn(high, low) +
        L.text("ef") + L.line.prio(high) + L.text("gh")
    ).grouped
    val compiled = compile(layout)

    assertEquals(solve(compiled, 12), Result("abcd cdef gh", 12, 0, 0))
    assertEquals(solve(compiled, 7), Result("abcd cd\nef\ngh", 7, 1, 1))
    assertEquals(solve(compiled, 5), Result("abcd\ncd\nef gh", 5, 1, 1))
    assertEquals(solve(compiled, 4), Result("abcd\ncd\nef\ngh", 4, 2, 2))
  }

  test("a parent defers a ranked child trial that leaves the focused line overflowing") {
    val route = 1
    val nested = Group((Text("fg") + SoftLine("") + Text("ijklmn") + HardLine + Text("tail")).indent(3))
    val layout = Group(Text("abcde") + SoftLine() + nested.prio(route), rollback = Set(route))

    assertEquals(solve(compile(layout), 8), Result("abcde\nfgijklmn\ntail", 8, 1, 2))
  }

  test("if all trials defer, force the highest tier and restart") {
    val low = 0
    val high = 1
    val layout = Group(Text("abcd") + SoftLine().prio(low) + Text("x") + SoftLine().prio(high) + Text("y"),
      rollback = Set(low, high))

    assertEquals(solve(compile(layout), 3), Result("abcd\nx\ny", 4, 2, 3))
  }

  test("a terminal lambda wraps before the dots and its closer follows the chain indent") {
    val lambda = 1
    val dotBreak = SoftLine("")
    val lambdaBreak = SoftLine().prio(lambda)
    val body = (lambdaBreak + Text("use(x)")).indent(2).prio(lambda)
    val tail = dotBreak + Text(".b") + dotBreak + Text(".f{ x =>") + body + lambdaBreak + Text("}")
    val compiled = compile(Group(Text("a") + tail.indent(2)))

    assertEquals(render(compiled, 30), "a.b.f{ x => use(x) }")
    assertEquals(solve(compiled, 11), Result("a.b.f{ x =>\n  use(x)\n}", 11, 1, 1))
    assertEquals(solve(compiled, 10), Result("a\n  .b\n  .f{ x =>\n    use(x)\n  }", 10, 2, 2))
  }

  test("a wrapped call inherits the equals indent only when the equals break is taken") {
    val args = 1
    val edge = SoftLine("").prio(args)
    val arguments = edge + Text("one,") + SoftLine().prio(args) + Text("two")
    val call = Text("Foo(") + arguments.hardIndent(2) + edge + Text(")")
    val compiled = compile(Group(Text("val longName =") + (SoftLine() + call).indent(2)))

    assertEquals(render(compiled, 80), "val longName = Foo(one, two)")
    assertEquals(render(compiled, 19), "val longName = Foo(\n  one,\n  two\n)")
    assertEquals(render(compiled, 18), "val longName =\n  Foo(one, two)")
    assertEquals(render(compiled, 14), "val longName =\n  Foo(\n    one,\n    two\n  )")
  }

  test("verbatim overflow stays intact and repair continues on a later line") {
    val raw = "abcdefghijk\r\n\tinside\n  keep"
    val layout = Group(Text(raw).hardIndent(4) + HardLine + Text("abc") + SoftLine() + Text("def"))

    assertEquals(solve(compile(layout), 5), Result(raw + "\nabc\ndef", 12, 1, 1))
  }

  test("aligned breaks use the entry column, then restore the enclosing indent") {
    val literal = Align(Text("\"\"\"|one") + Indent(3, HardLine + Text("|two\"\"\""), always = true).prio(1))
    val layout = Text("val s = ") + literal + Text(".stripMargin") + HardLine + Text("end")
    assertEquals(render(compile(layout), 80), "val s = \"\"\"|one\n           |two\"\"\".stripMargin\nend")
  }

  test("breaking a prefix updates the alignment of later lines") {
    val edge = SoftLine().prio(0)
    val body = Align(Text("x") + HardLine + Text("a") + edge + Text("bbbb"))
    val layout = Group(Text("12345") + edge + body)

    assertEquals(solve(compile(layout), 10), Result("12345\nx\na\nbbbb", 5, 1, 1))
  }

  test("rollback measures a clipped aligned line from its original anchor") {
    val body = Align(Text("open") + (HardLine + Text("aa")).hardIndent(2) +
      SoftLine().prio(1) + Text("bbb") + SoftLine().prio(0) + Text("cc"))
    val layout = Group(Text("key: ") + body, rollback = Set(1))

    assertEquals(solve(compile(layout), 11), Result("key: open\n       aa\n     bbb cc", 11, 1, 1))
  }
}
