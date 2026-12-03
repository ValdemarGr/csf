package csf

import munit.FunSuite
import scala.meta.*

class ChainSuite extends FunSuite {
  private given Dialect = dialects.Scala3

  private def structure(value: Any): Any = value match {
    case Term.Block(List(term: Term)) => structure(term)
    case tree: Tree => (tree.productPrefix, tree.productIterator.map(structure).toList)
    case values: List[?] => values.map(structure)
    case value: Option[?] => value.map(structure)
    case other => other
  }

  private def format(source: String, columns: Int = 100): String = {
    val result = Formatter.format(source, columns).fold(error => fail(error.getMessage), identity)
    val reparsed = {
      given Dialect = dialects.Scala3.withAllowSignificantIndentation(false)
      result.parse[Source].get
    }
    assertEquals(structure(reparsed), structure(source.parse[Source].get), result)
    assertEquals(
      result.tokenize.get.collect { case comment: Token.Comment => comment.text }.toList,
      source.tokenize.get.collect { case comment: Token.Comment => comment.text }.toList,
    )
    assertEquals(Formatter.format(result, columns), Right(result))
    result
  }

  test("short method parameterless and nested chains collapse to one line") {
    assertEquals(format("val result=xs.map(f).filter(p).toList"),
      "val result = xs.map(f).filter(p).toList\n")
    assertEquals(format("val result=stream\n  .compile\n  .drain"),
      "val result = stream.compile.drain\n")
    assertEquals(format("val result=consume(left.first().second()).third().fourth()"),
      "val result = consume(left.first().second()).third().fourth()\n")
    assertEquals(format("val result=value.map(f)"), "val result = value.map(f)\n")
  }

  test("a chain fitting exactly 100 columns including its line prefix stays inline") {
    val receiver = "r" * (100 - "val result = .first().second()".length)
    val expected = s"val result = $receiver.first().second()\n"

    assertEquals(expected.linesIterator.next().length, 100)
    assertEquals(format(s"val result=$receiver.first().second()"), expected)
  }

  test("a single dot wraps before its call arguments") {
    val source = "val result = service.find(first, second)"

    assertEquals(format(source, columns = source.length), source + "\n")
    assertEquals(format(source, columns = source.length - 1),
      "val result = service\n  .find(first, second)\n")
  }

  test("an overflowing mapN breaks its single dot and keeps both sides compact") {
    val receiver = "  (arg[BigDecimal](\"amount\"), arg[String](\"description\"))"
    val call = ".mapN(model.Sales.UserSuppliedFee.apply)"
    val source = s"object O {\n$receiver$call\n}\n"
    val inlineWidth = receiver.length + call.length

    assertEquals(format(source, columns = inlineWidth), source)
    assertEquals(format(source, columns = inlineWidth - 1), s"object O {\n$receiver\n    $call\n}\n")
  }

  test("dot breaks take priority over wrapping a lambda argument") {
    val source = "val deletedCases: TopicSource[UUID] = es.caseDeleted.filterOrgs(o).through(_.map(_.caseId))"

    assertEquals(format(source, columns = source.length), source + "\n")
    assertEquals(format(source, columns = source.length - 1),
      "val deletedCases: TopicSource[UUID] = es\n" +
        "  .caseDeleted\n  .filterOrgs(o)\n  .through(_.map(_.caseId))\n")
  }

  test("dot breaks take priority over moving the chain below equals") {
    val receiver = "r" * (101 - "val result = .first().second()".length)
    assertEquals(s"val result = $receiver.first().second()".length, 101)
    assertEquals(format(s"val result=$receiver.first().second()"),
      s"val result = $receiver\n  .first()\n  .second()\n")

    val overflowingReceiver = "r" * (101 - "val result = ".length)
    assertEquals(s"val result = $overflowingReceiver".length, 101)
    assertEquals(format(s"val result=$overflowingReceiver.first().second()"),
      s"val result =\n  $overflowingReceiver\n    .first()\n    .second()\n")
  }

  test("an overflowing receiver moves below equals before wrapping its dots") {
    val source = "object O { implicit lazy val casesEvent: Union[IO,CasesEvent] = " +
      "union[IO,CasesEvent](\"CreditlinkCasesEvent\").subtype[CasesEvent.Update].subtype[CasesEvent.Subscribed] }"

    assertEquals(format(source, columns = 100),
      "object O {\n  implicit lazy val casesEvent: Union[IO, CasesEvent] =\n" +
        "    union[IO, CasesEvent](\"CreditlinkCasesEvent\")\n" +
        "      .subtype[CasesEvent.Update]\n      .subtype[CasesEvent.Subscribed]\n}\n")
    assertEquals(format(source, columns = 101),
      "object O {\n  implicit lazy val casesEvent: Union[IO, CasesEvent] = union[IO, CasesEvent](\"CreditlinkCasesEvent\")\n" +
        "    .subtype[CasesEvent.Update]\n    .subtype[CasesEvent.Subscribed]\n}\n")
  }

  test("terminal call scopes wrap independently after the dots break") {
    val source = "val x=a.b.d.e.f{y=>work(y);y}"
    val inlineBody = "\n  work(y)\n  y\n}\n"
    val inline = "val x = a.b.d.e.f{ y =>" + inlineBody
    val inlineWidth = inline.linesIterator.next().length

    assertEquals(format(source, columns = inlineWidth), inline)
    assertEquals(format(source, columns = inlineWidth - 1),
      "val x = a\n  .b\n  .d\n  .e\n  .f{ y =>\n    work(y)\n    y\n  }\n")
    assertEquals(format("val x=a.b[Int](z).d.e.f{y=>work(y);y}"),
      "val x = a.b[Int](z).d.e.f{ y =>" + inlineBody)

    val parenthesized = "val x=a.b.d.e.f(one,two,three)"
    val parenInline = "val x = a.b.d.e.f(one, two, three)"
    assertEquals(format(parenthesized, columns = parenInline.length), parenInline + "\n")
    assertEquals(format(parenthesized, columns = "  .f(one, two, three)".length),
      "val x = a\n  .b\n  .d\n  .e\n  .f(one, two, three)\n")
    assertEquals(format(parenthesized, columns = "  .f(one, two, three)".length - 1),
      "val x = a\n  .b\n  .d\n  .e\n  .f(\n    one,\n    two,\n    three\n  )\n")
  }

  test("qualified calls break single dots and keep fitting braced openers inline") {
    val source =
      "val input = TextInput.register(env.context.commands, env.context.queue, env.context.frees, env.context.pending)"

    assertEquals(format(source),
      "val input = TextInput\n" +
        "  .register(env.context.commands, env.context.queue, env.context.frees, env.context.pending)\n")
    assertEquals(format("val done = env.context.commands.addHandler[Result] { " +
      "for { selectedShip <- GameplayPanels.selectedShip; states <- decl.read[State] } " +
      "yield (request, result) => use(request, result) }"),
      "val done = env.context.commands.addHandler[Result] {\n" +
        "  for {\n    selectedShip <- GameplayPanels.selectedShip\n    states <- decl.read[State]\n" +
        "  } yield (request, result) => use(request, result)\n}\n")
  }

  test("a too-wide opener breaks its dots and keeps fitting arguments inline") {
    val source = "val x=a.b.c(d)"

    assertEquals(format(source, columns = 14), "val x = a\n  .b\n  .c(d)\n")
    assertEquals(format(source, columns = 13), "val x = a\n  .b\n  .c(d)\n")
    assertEquals(format("val x=abc.de.f(d)", columns = 10), "val x =\n  abc\n    .de\n    .f(d)\n")
  }

  test("a braced call wraps after its single dot and keeps its tuple receiver compact") {
    val source = "object O{(iVar,recurringKind).mapN{case(value,kind)=>" +
      "kind.map(entry=>value.as(PublicRecurringKind(entry.id,entry.name,entry.variant)))}}"
    val body = "      kind.map(entry => value.as(PublicRecurringKind(entry.id, entry.name, entry.variant)))"

    assertEquals(format(source, columns = body.length),
      s"object O {\n  (iVar, recurringKind)\n    .mapN{ case (value, kind) =>\n$body\n    }\n}\n")
  }

  test("a parenthesized argument wraps only after breaking its dot") {
    val source = "object O{(first,second).mapN(alpha,beta)}"
    val call = "    .mapN(alpha, beta)"

    assertEquals(format(source, columns = call.length),
      s"object O {\n  (first, second)\n$call\n}\n")
    assertEquals(format(source, columns = call.length - 1),
      "object O {\n  (first, second)\n    .mapN(\n      alpha,\n      beta\n    )\n}\n")
  }

  test("a single-expression collect wraps dots before breaking its body and closer together") {
    val prefix = "object Example {\n"
    val flat = "  source.values.ready.collect{ case Some(x) => use(x) }"
    val dotted = "  source\n    .values\n    .ready\n"
    val flatStep = "    .collect{ case Some(x) => use(x) }"
    val brokenStep = "    .collect{ case Some(x) =>\n      use(x)\n    }"

    List("" -> "", ".filter(p)" -> "\n    .filter(p)").foreach { (inlineTail, brokenTail) =>
      val source = prefix + flat + inlineTail + "\n}\n"
      assertEquals(format(source, columns = (flat + inlineTail).length), source)
      assertEquals(format(source, columns = flatStep.length),
        prefix + dotted + flatStep + brokenTail + "\n}\n")
      assertEquals(format(source, columns = flatStep.length - 1),
        prefix + dotted + brokenStep + brokenTail + "\n}\n")
    }
  }

  test("the collect arrow breaks before a nested call breaks its arguments") {
    val body = "      combine(firstArgument, secondArgument)"
    val source = "object Example{source.values.ready.collect{case Some(x)=>combine(firstArgument,secondArgument)}}"
    val opener = "object Example {\n  source\n    .values\n    .ready\n    .collect{ case Some(x) =>\n"
    val closer = "\n    }\n}\n"

    assertEquals(format(source, columns = body.length), opener + body + closer)
    assertEquals(format(source, columns = body.length - 1),
      opener + "      combine(\n        firstArgument,\n        secondArgument\n      )" + closer)
  }

  test("a multiline braced collect splits its chain only when the case opener cannot fit") {
    val source = "object Example{source.values.ready.collect{case Some(x)=>{prepare(x);use(x)}}}"
    val header = "  source.values.ready.collect{ case Some(x) =>"
    assertEquals(format(source, columns = header.length),
      s"object Example {\n$header\n    prepare(x)\n    use(x)\n  }\n}\n")
    assertEquals(format(source, columns = header.length - 1),
      "object Example {\n  source\n    .values\n    .ready\n    .collect{ case Some(x) =>\n" +
        "      prepare(x)\n      use(x)\n    }\n}\n")
  }

  test("a chain resumes at the closing brace while the block body wraps independently") {
    val source = "object Example{source.values.ready.map{x=>combine(abcdefghij,ijklmnop) // footer\n}.filter(p)}"
    val result = format(source, columns = 31)

    assertEquals(result,
      "object Example {\n  source.values.ready.map{ x =>\n" +
        "    combine(\n      abcdefghij,\n      ijklmnop\n    )\n" +
        "    // footer\n  }.filter(p)\n}\n")
    assert(result.linesIterator.forall(_.length <= 31), result)
    assertEquals(format(source.replace(".filter(p)", ".firstLongFilter().secondOne()"), columns = 31),
      "object Example {\n  source\n    .values\n    .ready\n    .map{ x =>\n" +
        "      combine(\n        abcdefghij,\n        ijklmnop\n      )\n" +
        "      // footer\n    }\n    .firstLongFilter()\n    .secondOne()\n}\n")
    assertEquals(format("val result=source.values.ready.map{x=>use(x)}.size"),
      "val result = source.values.ready.map{ x => use(x) }.size\n")
  }

  test("adjacent wrapped calls share the chain base in both dot layouts") {
    val source = "object O{receiver.a.b({first;second}).filter({third;fourth})}"

    assertEquals(format(source, columns = 15),
      "object O {\n  receiver.a.b(\n    {\n      first\n      second\n    }\n  ).filter(\n" +
        "    {\n      third\n      fourth\n    }\n  )\n}\n")
    assertEquals(format(source, columns = 14),
      "object O {\n  receiver\n    .a\n    .b(\n      {\n        first\n        second\n      }\n    )\n" +
        "    .filter(\n      {\n        third\n        fourth\n      }\n    )\n}\n")
  }

  test("parentheses around a partial function allow the call to stay inline") {
    assertEquals(format("object Example{source.values.ready.collect({case Some(x)=>x})}"),
      "object Example {\n  source.values.ready.collect({ case Some(x) => x })\n}\n")
  }

  test("a yield lambda body keeps its terminal braced call opener together") {
    assertEquals(format("val result=for{item<-values}yield x=>x.context.ships.foreach{ship=>prepare(ship);use(ship)}"),
      "val result =\n  for {\n    item <- values\n  } yield x =>\n" +
        "    x.context.ships.foreach{ ship =>\n      prepare(ship)\n      use(ship)\n    }\n")
  }

  test("overflowing parameterless chains use one shared continuation indent") {
    val receiver = "r" * 86
    assertEquals(format(s"val result=$receiver.compile.drain"),
      s"val result = $receiver\n  .compile\n  .drain\n")
  }

  test("curried arguments stay attached when the shared dot tier breaks") {
    val firstType = "LongType" * 5
    val secondType = "OtherType" * 4
    assertEquals(format(s"val result=service.load[$firstType](id)(ctx).map[$secondType](f).value"),
      s"val result = service\n  .load[$firstType](id)(ctx)\n  .map[$secondType](f)\n  .value\n")
  }

  test("selectors can share the closing line of a multiline lambda argument") {
    val first = "a" * 50
    val second = "b" * 43
    val expected = "val result = values.map(x =>\n  {\n    prepare(x)\n    x\n  }\n" +
      s").$first().$second()\n"

    assertEquals(s").$first().$second()".length, 100)
    assertEquals(format(s"val result=values.map(x=>{prepare(x);x}).$first().$second()"), expected)
  }

  test("selectors can share the closing line of a multiline block argument") {
    val first = "a" * 50
    val second = "b" * 43
    val expected = "val result = service.run(\n  {\n    prepare()\n    value\n  }\n" +
      s").$first().$second()\n"

    assertEquals(s").$first().$second()".length, 100)
    assertEquals(format(s"val result=service.run({prepare();value}).$first().$second()"), expected)
  }

  test("lambda body calls wrap their arguments independently of the enclosing chain") {
    val first = "first" + "Argument" * 5
    val second = "second" + "Argument" * 5
    val result = format(s"val result=values.map(x=>combine($first,$second)).filter(p)")

    assertEquals(result, "val result = values\n  .map(x =>\n" +
      s"    combine(\n      $first,\n      $second\n    )\n  )\n  .filter(p)\n")
    assert(result.linesIterator.forall(_.length <= 100), result)
  }

  test("an enclosing infix expression preserves width limits after multiline chain arguments") {
    val first = "a" * 50
    val second = "b" * 40
    val result = format(s"val result=left + service.run({prepare();value}).$first().$second()")

    assert(result.linesIterator.forall(_.length <= 100), result)
  }

  test("between-step comments retain their order and aligned continuation dots") {
    val result = format("val result=value.first() // first\n.second() /* second */ .third()")

    assert(result.contains("\n    .second()"), result)
    assert(result.contains("\n    .third()"), result)
  }

  test("long package import type and stable pattern paths remain unsplit") {
    val qualifier = "namespace" + "x" * 80
    val path = s"$qualifier.deep.inner"
    val source = s"package $path\nimport $path.Token\n" +
      s"object Example{val value:$path.Token=input;val result=input match{" +
      s"case $path.Token=>first;case Some($path.Token)=>second;case _=>other}}"
    val result = format(source)

    assert(result.startsWith(s"package $path\nimport $path.Token\n"), result)
    assert(result.contains(s"val value: $path.Token =\n    input"), result)
    assert(result.contains(s"case $path.Token =>"), result)
    val extracted = result.parse[Source].get.collect {
      case pattern: Pat.Extract => pattern.argClause.values.head.pos.text
    }
    assertEquals(extracted, List(s"$path.Token"))
  }

  test("short grouped receivers and expression qualifications remain inline") {
    assertEquals(format("val result=(left+right).normalize.result"),
      "val result = (left + right).normalize.result\n")
    assertEquals(format("val result=java.time.Instant.now().toString"),
      "val result = java.time.Instant.now().toString\n")
  }

  test("the Sales mail-content call remains entirely inline when it fits") {
    val source = "val result=TemplatingDB.getMailGenContentHxl(o,id).flatMapF(R.fromOption(UpsertError.MailContentNotFound(id))(_))"

    assertEquals(format(source, columns = 200),
      "val result = TemplatingDB.getMailGenContentHxl(o, id).flatMapF(R.fromOption(UpsertError.MailContentNotFound(id))(_))\n")
  }

  test("the wrapped Sales mail-content argument uses both chain and call indent") {
    val expression = "TemplatingDB.getMailGenContentHxl(o,id).flatMapF(R.fromOption(UpsertError.MailContentNotFound(id))(_))"
    val source = "object A{" * 7 + expression + "}" * 7
    val opening = (0 until 7).map(depth => "  " * depth + "object A {").mkString("\n") + "\n"
    val closing = (0 until 7).reverse.map(depth => "  " * depth + "}").mkString("\n") + "\n"
    val expected = opening +
      "              TemplatingDB\n" +
      "                .getMailGenContentHxl(o, id)\n" +
      "                .flatMapF(\n" +
      "                  R.fromOption(UpsertError.MailContentNotFound(id))(_)\n" +
      "                )\n" + closing
    val result = format(source, columns = 78)

    assertEquals(result, expected)
    assert(result.linesIterator.forall(_.length <= 78), result)
  }
}
