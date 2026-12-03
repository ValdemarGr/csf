package csf

import csf.layout.ImmutablePrettyPrinter.{Layout, Layout as L}
import scala.collection.mutable.ArrayBuffer
import scala.meta.*
import scala.meta.internal.prettyprinters.TreeSyntacticGroup
import scala.meta.internal.tokens.Chars.isOperatorPart
import scala.meta.internal.trees.XtensionTreesName
import scala.meta.trees.Origin

private[csf] object Printer {
  // Nested groups expose a single rank to their parent.
  private val infixPrio = 6
  private val dotsPrio = 5
  private val equalsPrio = 4
  private val exprPrio = 3
  private val namedArgEqualsPrio = 2
  private val receiverPrio = 1

  private val assignmentSeparator = L.text(" =")
  private val functionArrow = L.text(" => ")
  private val arrowSuffix = L.text(" =>")
  private val casePrefix = L.text("case ")
  private val commaSpace = L.comma + L.space
  private val commaLine = L.comma + L.line
  private val softCloseBrace = L.line + L.char('}')
  private val emptyParentheses = L.text("()")

  private def delimited(left: Layout, body: Layout, right: Layout, edge: Layout = L.lineBreak): Layout =
    (left + (edge + body).hardIndent(2) + edge + right).grouped

  private enum ChainStep {
    case Select(name: Layout, leading: Option[Layout])
    case Suffix(body: Layout)

    def doc(edge: Layout): Layout = this match {
      case Select(name, leading) => leading.getOrElse(edge) + L.char('.') + name
      case Suffix(body) => body
    }
  }

  private final case class Chain(base: Term, suffixes: Vector[Term], allowDotBreaks: Boolean)

  private final case class InfixStep(operator: Layout, operand: Layout)

  private final case class InfixPart(
      first: Layout,
      rest: Vector[InfixStep] = Vector.empty,
      multiline: Boolean = false,
  ) {
    def doc: Layout = if (rest.isEmpty) first else body.grouped

    def body: Layout = if (rest.isEmpty) first.grouped.prio(exprPrio) else {
      val edge = if (multiline) L.hardLine else L.line.prio(infixPrio)
      def operand(value: Layout): Layout = value.grouped.prio(exprPrio)
      val tail = edge + operand(rest.head.operand) + L.cat(rest.iterator.drop(1).map { step =>
        step.operator + edge + operand(step.operand)
      })
      val continuation = if (multiline) tail.hardIndent(2) else tail.indent(2).prio(infixPrio)
      operand(first) + rest.head.operator + continuation
    }

    def surround(leading: Layout, trailing: Layout): InfixPart =
      if (rest.isEmpty) copy(first = leading + first + trailing)
      else if (trailing.isEmpty) copy(first = leading + first)
      else {
        val last = rest.last
        copy(first = leading + first,
          rest = rest.updated(rest.size - 1, last.copy(operand = last.operand + trailing)),
          multiline = true)
      }
  }

  private enum InfixWork {
    case Visit(value: Term)
    case Operand(outer: Term.ApplyInfix, value: Term)
    case Operator(value: Term.ApplyInfix, leading: Layout, before: Int)
    case Finish(leading: Layout, before: Int, beforeComments: Int, lhs: InfixPart, name: Term.Name,
        operator: Layout, attached: Boolean)
    case CloseBlock(value: Term.Block, leading: Layout)
    case CloseGroup
    case CloseParens(before: Int)
    case CloseArgument(value: Term.ArgClause, before: Int)
  }

  def print(source: Source, options: FormatOptions): Either[FormatError, Layout] = {
    try Right(new Renderer(source, options).print())
    catch { case error: FormatError => Left(error) }
  }

  private final class Renderer(source: Source, options: FormatOptions) {
    private given Dialect = dialects.Scala3
    private val commentTokens = source.tokens.iterator.collect {
      case comment: Token.Comment => comment
    }.toArray
    private var commentIndex = 0
    private var hardLineCount = 0

    def print(): Layout = tree(source)

    // Track mandatory breaks while building the layout.
    private def hardLine: Layout = {
      hardLineCount += 1
      L.hardLine
    }

    private def parenthesized(body: => Layout): Layout = {
      val before = hardLineCount
      val contents = body
      parenthesized(contents, hardLineCount != before)
    }

    private def parenthesized(contents: Layout, multiline: Boolean): Layout =
      if (multiline) L.char('(') + (hardLine + contents).hardIndent(2) + hardLine + L.char(')')
      else delimited(L.char('('), contents, L.char(')'))

    private def controlCondition(condition: Term, keyword: String): Layout =
      options.controlSyntax match {
        case ControlSyntax.New =>
          val leading = leadingComments(condition, lineStart = true)
          val contents = if (leading.isEmpty) L.space + syntax(condition)
          else (hardLine + leading + syntax(condition)).hardIndent(2)
          contents + L.space + L.text(keyword)
        case ControlSyntax.Old =>
          L.space + parenthesized(tree(condition, lineStart = true))
      }

    @annotation.tailrec
    private def expression(value: Term): Term = value match {
      case block: Term.Block if !argumentBlock(block) && !block.parent.exists {
            case _: Term.QuotedMacroExpr | _: Term.SplicedMacroExpr => true
            case _ => false
          } => block.stats match {
        case (single: Term) :: Nil => expression(single)
        case _ => block
      }
      case _ => value
    }

    private def arrowTail(amount: Int)(body: => Layout): Layout =
      expressionTail(amount)(body)

    private def continuation(body: Layout, priority: Int = 0, amount: Int = 2): Layout =
      (L.line.prio(priority) + body).indent(amount).prio(priority)

    private def hardContinuation(body: Layout, amount: Int = 2): Layout =
      (hardLine + body).hardIndent(amount)

    private def expressionTail(amount: Int, priority: Int = 0)(body: => Layout): Layout = {
      val before = hardLineCount
      val beforeComments = commentIndex
      val contents = body
      val multiline = hardLineCount != before ||
        (commentIndex > beforeComments && commentTokens(commentIndex - 1).text.startsWith("//"))
      if (contents.isEmpty) L.empty
      else if (multiline) hardContinuation(contents, amount)
      else continuation(contents, priority, amount).grouped
    }

    private def withRhsFooter(term: Term, expr: Layout): Layout = {
      val footer = tokenComments(term, term.endOffset)
      if (footer.isEmpty) expr else expr + hardLine + footer
    }

    private def assignmentContinuation(body: Layout, multiline: Boolean, priority: Int = equalsPrio): Layout =
      (if (multiline) hardContinuation(body) else continuation(body, priority)).grouped

    private def assignmentBody(value: Tree, allowBreak: Boolean = true, callEqualsPrio: Int = equalsPrio): Layout = {
      val body = if (!allowBreak) namedAssignmentBody(value) else value match {
        case block: Term.Block if argumentBlock(block) => argumentAssignmentBody(block)
        case term: Term => {
          val canonical = expression(term)
          canonical match {
            case _: Term.Block => L.space + requiredBlock(term, compactEmpty = false)
            case _ if bracedLambda(canonical) => L.space + tree(term)
            case _ if rhsCommentNeedsBlock(term, canonical) =>
              L.space + requiredBlock(term, compactEmpty = false)
            case _: Term.PartialFunction => L.space + tree(term)
            case call: (Term.Apply | Term.ApplyType | Term.Select) =>
              val leading = leadingComments(term, lineStart = true)
              val parts = chainStructure(call)
              val hasArguments = parts.suffixes.exists {
                case step: Term.Apply =>
                  val args = step.argClause
                  args.values.nonEmpty || args.mod.nonEmpty ||
                    (firstCommentLine(args.endOffset).nonEmpty && args.tokens.exists(_.isInstanceOf[Token.Comment]))
                case _ => false
              }
              val before = hardLineCount
              val rhs = leading + withRhsFooter(term, chainBody(parts))
              val priority = if (hasArguments) callEqualsPrio else equalsPrio
              assignmentContinuation(rhs, leading.nonEmpty || (!hasArguments && hardLineCount != before), priority)
            case call: Term.ApplyInfix =>
              val leading = leadingComments(term, lineStart = true)
              val before = hardLineCount
              val rhs = leading + withRhsFooter(term, infix(call).body)
              assignmentContinuation(rhs, leading.nonEmpty || hardLineCount != before)
            case _ => expressionTail(2, priority = equalsPrio)(tree(term, lineStart = true).grouped.prio(exprPrio))
          }
        }
        case _: Ctor.Block => L.space + tree(value)
        case refinement: Type.Refine if refinement.tpe.isEmpty => L.space + tree(value)
        case _ => expressionTail(2, priority = equalsPrio)(tree(value, lineStart = true).grouped.prio(exprPrio))
      }
      assignmentSeparator + body
    }

    private def argumentAssignmentBody(block: Term.Block): Layout = {
      val owner = block.parent.getOrElse(block)
      var index = commentIndex
      while (index < commentTokens.length && commentTokens(index).end <= block.endOffset) index += 1
      val footer = index < commentTokens.length && commentTokens(index).end <= owner.endOffset
      if (footer) L.space + parenthesized {
        val contents = tree(block, lineStart = true)
        contents + hardLine + tokenComments(owner, owner.endOffset)
      }
      else L.space + tree(block)
    }

    private def namedAssignmentBody(value: Tree): Layout = {
      val before = hardLineCount
      // Sequence patterns cannot be parenthesized or start an indentation region.
      val repeated = value.isInstanceOf[Pat.Repeated]
      val leading = leadingComments(value, lineStart = true)
      if (hardLineCount == before || repeated) {
        val body = tree(value)
        (if (leading.isEmpty) L.space else hardLine + leading) + body
      } else {
        val body = leading + tree(value)
        val owner = value.parent.getOrElse(value)
        val footer = tokenComments(owner, owner.endOffset)
        val contents = if (footer.isEmpty) body else body + hardLine + footer
        L.space + parenthesized(contents, multiline = true)
      }
    }

    @annotation.tailrec
    private def namedRhsStart(value: Tree): Tree = value match {
      case pattern: Pat.Var => namedRhsStart(pattern.name)
      case pattern: Pat.Typed => namedRhsStart(pattern.lhs)
      case pattern: Pat.Bind => namedRhsStart(pattern.lhs)
      case pattern: Pat.Alternative => namedRhsStart(pattern.lhs)
      case pattern: Pat.Extract => namedRhsStart(pattern.fun)
      case pattern: Pat.ExtractInfix => namedRhsStart(pattern.lhs)
      case pattern: Pat.Repeated => namedRhsStart(pattern.name)
      case pattern: Pat.Interpolate => namedRhsStart(pattern.prefix)
      case pattern: Pat.Macro => namedRhsStart(pattern.body)
      case variable: Type.Var => namedRhsStart(variable.name)
      case lambda: Type.AnonymousLambda => namedRhsStart(lambda.tpe)
      case macroType: Type.Macro => namedRhsStart(macroType.body)
      case _ => value
    }

    private def rhsCommentNeedsBlock(value: Term, canonical: Term): Boolean =
      blockHasFooter(value, canonical) || commentTokens.iterator.drop(commentIndex)
        .takeWhile(_.end <= canonical.begOffset).exists(_.text.contains('\n'))

    private def blockHasFooter(value: Term, canonical: Term): Boolean = value match {
      case block: Term.Block if !(block eq canonical) && commentIndex < commentTokens.length => {
        var index = commentIndex
        while (index < commentTokens.length && commentTokens(index).start < canonical.endOffset) index += 1
        index < commentTokens.length && commentTokens(index).end <= block.endOffset
      }
      case _ => false
    }

    private def closeArrowArgument(body: => Layout): Layout = {
      val before = hardLineCount
      val contents = body
      if (hardLineCount != before) contents + hardLine + L.char('}')
      else (contents + softCloseBrace).grouped
    }

    private def bracedArrowHead(header: => Layout): Layout = {
      val before = hardLineCount
      val contents = header
      val opening = if (hardLineCount != before) hardLine else L.space
      L.char('{') + (opening + contents).hardIndent(2)
    }

    private def arrowBody(header: => Layout, braced: Boolean = false)(body: => Layout): Layout = {
      if (braced) closeArrowArgument(bracedArrowHead(header) + arrowTail(2)(body))
      else (header + arrowTail(2)(body).prio(1)).grouped
    }

    private def templateHeader(value: Template): Layout = {
      val givenDefinition = value.parent.collect { case definition: Defn.Given => definition }
      val isAnonymous = value.parent.exists(_.isInstanceOf[Term.NewAnonymous])
      val ancestry = value.earlyClause.toVector ++ value.inits.iterator.toVector
      val inherited = if (ancestry.isEmpty) L.empty
      else {
        val keyword = if (givenDefinition.nonEmpty || isAnonymous) L.empty else L.text("extends")
        val parents = ancestry.iterator.zipWithIndex.map { case (parent, index) =>
          if (keyword.isEmpty && index == 0) tree(parent) else spaced(parent)
        }.toVector
        keyword + L.intercalate(L.text(" with"), parents)
      }
      val derived = value.derives.iterator.map(spaced(_)).toVector
      val derives = if (derived.isEmpty) L.empty
      else L.text("derives") + L.intercalate(L.comma, derived)
      val withBody = givenDefinition.exists(definition => !givenUsesArrows(definition.paramClauseGroups))
      L.spread(Vector(inherited, derives, if (withBody) L.text("with") else L.empty).filter(_.nonEmpty))
    }

    private def templateSuffix(value: Template): Layout = {
      val inherited = value.earlyClause.nonEmpty || value.inits.nonEmpty
      val (header, commented) = if (inherited) {
        (arrowTail(2) {
          leadingComments(value, lineStart = true) + templateHeader(value)
        }, false)
      } else {
        val leading = leadingComments(value, lineStart = true)
        (leading + templateHeader(value), leading.nonEmpty)
      }
      val body = tree(value.body)
      if (inherited) header + (if (body.isEmpty) L.empty else L.space + body)
      else {
        val contents = L.spread(Vector(header, body).filter(_.nonEmpty))
        if (contents.isEmpty) L.empty else (if (commented) hardLine else L.space) + contents
      }
    }

    private def methodSignature(
        name: Term.Name,
        groups: Iterable[Member.ParamClauseGroup],
        result: Option[Type],
    ): Layout = {
      val spelling = LeafPrinter.name(name)
      val nameDoc = spaced(name, _ => L.text(spelling))
      val clauses = ArrayBuffer.empty[Layout]
      var prefix = L.empty
      groups.iterator.foreach { group =>
        prefix = prefix + leadingComments(group) + tree(group.tparamClause)
        group.paramClauses.iterator.foreach { parameters =>
          val leading = leadingComments(parameters)
          val contents = clause(parameters, parameters.values, "(", ")",
            parameters.mod.fold(L.empty)(mod => tree(mod, lineStart = true)), grouped = false)
          clauses += prefix + leading + contents
          prefix = L.empty
        }
      }
      var suffix = prefix + result.fold(L.empty) { value =>
        val colon = if (groups.isEmpty && !spelling.endsWith("`") &&
          name.value.lastOption.exists(isOperatorPart)) L.text(" :") else L.char(':')
        colon + arrowTail(2)(tree(value, lineStart = true))
      }
      var index = clauses.length - 1
      while (index >= 0) {
        suffix = (clauses(index) + suffix).grouped
        index -= 1
      }
      nameDoc + suffix.prio(1)
    }

    private def firstCommentLine(before: Int): Option[Int] = {
      if (commentIndex < commentTokens.length && commentTokens(commentIndex).end <= before) {
        Some(commentTokens(commentIndex).pos.startLine)
      } else None
    }

    private def leadingComments(value: Tree, lineStart: Boolean = false): Layout = {
      if (commentIndex >= commentTokens.length) return L.empty
      val commentsInsideBraces = value match {
        case _: Pkg.Body | _: Ctor.Block | _: Term.EnumeratorsBlock => true
        case _: Term.ArgClause | _: Type.ArgClause | _: Term.ParamClause | _: Type.ParamClause |
            _: Member.ParamClauseGroup | _: Ctor.Primary => true
        case term: (Term.Block | Term.PartialFunction) if term.parent.exists {
            case arguments: Term.ArgClause => openingToken(arguments).exists(_.isInstanceOf[Token.LeftParen])
            case _ => false
          } => false
        case _: Term.PartialFunction => true
        case block: Term.Block if expression(block) eq block => true
        case template: Template if template.earlyClause.isEmpty && template.inits.isEmpty &&
            template.derives.isEmpty && canOmitEmptyBody(template.body) => true
        case body: Template.Body if canOmitEmptyBody(body) => true
        case block: Term.Block if bracedLambda(expression(block)) =>
          expression(block).isInstanceOf[Term.AnonymousFunction | Term.FunctionTerm | Term.PolyFunction |
            Term.PartialFunction]
        case function: (Term.AnonymousFunction | Term.FunctionTerm | Term.PolyFunction) => bracedLambda(function)
        case _ => false
      }
      if (value.begOffset < value.endOffset && !commentsInsideBraces) {
        val start = value match {
          case term: Term => expression(term)
          case _ => namedRhsStart(value)
        }
        val leading = comments(start.begOffset, separate = true)
        if (leading.isEmpty || lineStart) leading else hardLine + leading
      } else L.empty
    }

    private def tree(value: Tree, lineStart: Boolean = false): Layout = {
      val leading = leadingComments(value, lineStart)
      val body = syntax(value)
      if (leading.isEmpty) body else leading + body
    }

    private def spaced(value: Tree, emit: Tree => Layout = syntax): Layout = {
      val leading = leadingComments(value, lineStart = true)
      val body = emit(value)
      if (leading.nonEmpty) hardLine + leading + body
      else if (body.isEmpty) L.empty else L.space + body
    }

    private def comments(before: Int, separate: Boolean = false): Layout = {
      val start = commentIndex
      var result = L.empty
      while (commentIndex < commentTokens.length && commentTokens(commentIndex).end <= before) {
        val comment = commentTokens(commentIndex)
        if (commentIndex > start) {
          result = result + hardLine
        }
        result = result + verbatim(comment.text)
        commentIndex += 1
      }
      if (separate && commentIndex > start) result + hardLine else result
    }

    private def statementGap(previousLine: Int, nextLine: Int, forceBlank: Boolean = false): Layout = {
      if (forceBlank || nextLine > previousLine + 1) hardLine + hardLine
      else hardLine
    }

    private def tokenComments(value: Tree, before: Int): Layout = {
      if (commentIndex < commentTokens.length && value.begOffset < value.endOffset) comments(before)
      else L.empty
    }

    // Multiline token contents are data; structural nesting must not change them.
    private def verbatim(value: String): Layout = {
      hardLineCount += value.count(_ == '\n')
      L.text(value)
    }

    private def hasStripMargin(value: Tree): Boolean = value.parent.exists {
      case select: Term.Select if (select.qual eq value) && select.name.value == "stripMargin" =>
        !select.parent.exists {
          case call: Term.Apply => call.fun eq select
          case call: Term.ApplyType => call.fun eq select
          case _ => false
        }
      case _ => false
    }

    private def marginText(value: String): Layout = {
      val lines = value.split("\n", -1).toVector
      L.text(lines.head) + L.cat(lines.tail.map { line =>
        val content = line.dropWhile(_ <= ' ')
        val normalized = if (content.startsWith("|")) content else "|" + line
        hardLine + L.text(normalized)
      })
    }

    private def canAlignMargins(value: Term.Interpolate): Boolean = {
      // A leading splice can supply its own margin; adding one would change its value.
      val markedSplices = value.parts.init.forall { part =>
        val text = part.value.toString
        val newline = text.lastIndexOf('\n')
        newline < 0 || !text.substring(newline + 1).forall(_ <= ' ')
      }
      // Alignment must not shift verbatim data inside interpolation expressions.
      markedSplices && value.args.forall(_.tokens.forall { token =>
        token.text.indexOf('\n') < 0 ||
          (token.isInstanceOf[Token.Trivia] && !token.isInstanceOf[Token.Comment])
      })
    }

    private def statements(
        container: Tree,
        values: Iterable[Tree],
        emit: Tree => Layout = tree(_, lineStart = true),
    ): Layout = {
      val docs = ArrayBuffer.empty[Layout]
      val iterator = values.iterator.buffered
      var previousLine = -1
      var blankBefore = false
      while (iterator.hasNext) {
        val value = iterator.next()
        val startLine = value.pos.startLine
        val firstLine = firstCommentLine(value.begOffset).getOrElse(startLine)
        val before = comments(value.begOffset)
        val hasComments = before.nonEmpty
        // A normalized block footer can become a leading comment on reparse.
        val blankAfterComments = blankBefore && hasComments && firstLine <= previousLine + 1 &&
          startLine > commentTokens(commentIndex - 1).pos.endLine + 1
        val leading = if (!hasComments) L.empty
        else before + (if (blankAfterComments) hardLine + hardLine else hardLine)
        val body = value match {
          case function: Term.FunctionLike if iterator.hasNext && argumentClause(function).nonEmpty =>
            parenthesized(emit(function))
          case _ => emit(value)
        }
        val gap = if (previousLine < 0) L.empty
        else statementGap(previousLine, firstLine, forceBlank = blankBefore && !blankAfterComments)
        if (gap.nonEmpty) docs += gap
        if (leading.nonEmpty) docs += leading
        if (body.nonEmpty) docs += body
        val endLine = value.pos.endLine
        previousLine = if (commentIndex == 0) endLine
        else endLine.max(commentTokens(commentIndex - 1).pos.endLine)
        blankBefore = iterator.hasNext && needsBlankLine(value, iterator.head)
      }
      val remaining = tokenComments(container, container.endOffset)
      val gap = if (previousLine < 0) L.empty
      else if (remaining.nonEmpty) hardLine else L.empty
      if (gap.nonEmpty) docs += gap
      if (remaining.nonEmpty) docs += remaining
      L.cat(docs)
    }

    private def needsBlankLine(previous: Tree, next: Tree): Boolean = next match {
      case term: Term if expression(term).isInstanceOf[Lit.Unit] => previous match {
        case term: Term => !expression(term).isInstanceOf[Term.Apply]
        case definition: Defn.Val => !expression(definition.rhs).isInstanceOf[Lit.Unit]
        case _ => true
      }
      case _ => continuesPreviousStatement(next)
    }

    private def continuesPreviousStatement(value: Tree): Boolean = value match {
      case term: Term => expression(term) match {
        case _: Term.Block | _: Term.PartialFunction | _: Term.Tuple | _: Lit.Unit |
            _: Term.PolyFunction | _: Term.ApplyUnary => true
        case literal: Lit => LeafPrinter.isNegative(literal)
        case function: Term.FunctionTerm => function.paramClause.values match {
          case parameter :: Nil =>
            !function.paramClause.mod.exists(_.isInstanceOf[Mod.Implicit]) &&
              (parameter.decltpe.nonEmpty || function.paramClause.mod.nonEmpty)
          case _ => true
        }
        case call: Term.Apply =>
          TreeSyntacticGroup.groupNeedsParens(TreeSyntacticGroup.SimpleExpr1, syntacticGroup(call.fun)) ||
            continuesPreviousStatement(call.fun)
        case call: Term.ApplyType =>
          TreeSyntacticGroup.groupNeedsParens(TreeSyntacticGroup.SimpleExpr1, syntacticGroup(call.fun)) ||
            continuesPreviousStatement(call.fun)
        case select: Term.Select => expression(select.qual) match {
          case creation: Term.New if creation.init.argClauses.isEmpty => true
          case _ =>
            TreeSyntacticGroup.groupNeedsParens(TreeSyntacticGroup.SimpleExpr, syntacticGroup(select.qual)) ||
              continuesPreviousStatement(select.qual)
        }
        case infix: Term.ApplyInfix => expression(infix.lhs) match {
          case inner: Term.ApplyInfix =>
            TreeSyntacticGroup.opNeedsParens(infix.op, inner.op, true) || continuesPreviousStatement(infix.lhs)
          case _ => continuesPreviousStatement(infix.lhs)
        }
        case anonymous: Term.AnonymousFunction => continuesPreviousStatement(anonymous.body)
        case ascribed: Term.Ascribe =>
          TreeSyntacticGroup.groupNeedsParens(TreeSyntacticGroup.PostfixExpr, syntacticGroup(ascribed.expr)) ||
            continuesPreviousStatement(ascribed.expr)
        case annotated: Term.Annotate =>
          TreeSyntacticGroup.groupNeedsParens(TreeSyntacticGroup.PostfixExpr, syntacticGroup(annotated.expr)) ||
            continuesPreviousStatement(annotated.expr)
        case eta: Term.Eta =>
          TreeSyntacticGroup.groupNeedsParens(TreeSyntacticGroup.SimpleExpr1, syntacticGroup(eta.expr)) ||
            continuesPreviousStatement(eta.expr)
        case _ => false
      }
      case _ => false
    }

    private def braces(body: Layout, compactEmpty: Boolean = true): Layout = {
      if (body.isEmpty && compactEmpty) L.text("{}")
      else if (body.isEmpty) L.char('{') + hardLine + L.char('}')
      else L.char('{') + hardContinuation(body) + hardLine + L.char('}')
    }

    private def blockContents(value: Tree): Layout = value match {
      case block: Term.Block if !(expression(block) eq block) =>
        statements(block, block.stats, blockContents)
      case block: Term.Block => statements(block, block.stats)
      case _ => tree(value, lineStart = true)
    }

    private def requiredBlock(value: Term, compactEmpty: Boolean = true): Layout =
      braces(blockContents(value), compactEmpty)

    private def clause(
        container: Tree,
        values: Iterable[Tree],
        left: String,
        right: String,
        prefix: => Layout = L.empty,
        grouped: Boolean = true,
        forceMultiline: Boolean = false,
    ): Layout = {
      val before = hardLineCount
      val beforeComments = commentIndex
      val leading = prefix
      val docs = ArrayBuffer.empty[Layout]
      var firstComment = false
      values.iterator.foreach { value =>
        val leading = leadingComments(value, lineStart = true)
        if (docs.isEmpty) firstComment = leading.nonEmpty
        docs += leading + tree(value, lineStart = true)
      }
      val remaining = tokenComments(container, container.endOffset)
      val multiline = forceMultiline || remaining.nonEmpty || commentIndex != beforeComments ||
        (left == "(" && hardLineCount != before)
      val separator = if (multiline) L.comma + hardLine else commaLine
      val valuesDoc = L.intercalate(separator, docs)
      val body = if (leading.isEmpty) valuesDoc
      else leading + (if (docs.isEmpty) L.empty else if (firstComment) hardLine else L.space) + valuesDoc
      if (!multiline && left == "(" && right == ")" && docs.isEmpty && leading.isEmpty) emptyParentheses
      else if (!multiline) {
        if (grouped) delimited(L.text(left), body, L.text(right))
        else L.text(left) + (L.lineBreak + body).hardIndent(2) + L.lineBreak + L.text(right)
      }
      else {
        val contents = L.intercalate(hardLine, Vector(body, remaining).filter(_.nonEmpty))
        L.text(left) + (hardLine + contents).hardIndent(2) + hardLine + L.text(right)
      }
    }

    private def syntacticGroup(value: Tree): TreeSyntacticGroup = {
      import TreeSyntacticGroup.*
      value match {
        case term: Term if !(expression(term) eq term) => syntacticGroup(expression(term))
        case _: Name => Path
        case _: Lit => Literal
        case _: Term.Select | _: Term.This | _: Term.Super => Path
        case matching: Term.SelectMatch if matching.mods.isEmpty => Path
        case infix: Term.ApplyInfix => new InfixExpr(infix)
        case _: Term.ApplyUnary => PrefixExpr
        case _: Term.SelectPostfix | _: Term.Eta => PostfixExpr
        case function: (Term.AnonymousFunction | Term.FunctionTerm | Term.PolyFunction)
            if bracedLambda(function) => SimpleExpr
        case _: Term.AnonymousFunction | _: Term.FunctionTerm | _: Term.PolyFunction => Expr
        case _: Term.Block | _: Term.PartialFunction | _: Term.New | _: Term.NewAnonymous |
            _: Term.MacroLike => SimpleExpr
        case _: Term.Ref | _: Term.Apply | _: Term.ApplyType | _: Term.Tuple |
            _: Term.Interpolate | _: Term.Xml | _: Term.Placeholder => SimpleExpr1
        case _: Term => Expr1
        case infix: Type.ApplyInfix => new InfixTyp(infix)
        case lambda: Type.AnonymousLambda => syntacticGroup(lambda.tpe)
        case capturing: Type.Capturing => syntacticGroup(capturing.tpe)
        case _: Type.FunctionLikeType | _: Type.PolyFunction | _: Type.Lambda | _: Type.Match => Typ
        case _: Type.Refine => RefineTyp
        case _: Type.With => WithTyp
        case _: Type.Annotate => AnnotTyp
        case _: Type => SimpleTyp
        case infix: Pat.ExtractInfix => new InfixPat(infix)
        case _: Pat.Alternative => Pattern
        case _: Pat.Typed => Pattern1
        case _: Pat.Bind => Pattern2
        case _: Pat.Given => AnyPattern3
        case _ => SimplePattern
      }
    }

    private def inContext(context: TreeSyntacticGroup, value: Tree): Layout = {
      val canonical = value match {
        case term: Term => expression(term)
        case _ => value
      }
      val negativeLiteral = canonical match {
        case literal: Lit => LeafPrinter.isNegative(literal) &&
          (context.categories & TreeSyntacticGroup.Expr.categories) != 0 &&
          context.precedence > TreeSyntacticGroup.PrefixExpr.precedence
        case _ => false
      }
      if (negativeLiteral || TreeSyntacticGroup.groupNeedsParens(context, syntacticGroup(value))) {
        parenthesized {
          val body = tree(value, lineStart = true)
          body + parenthesisFooter(value)
        }
      } else tree(value)
    }

    private def parenthesisFooter(value: Tree): Layout = value match {
      case loop: Term.ForYield if commentIndex < commentTokens.length => loop.origin match {
          case parsed: Origin.ParsedPartial =>
            parsed.allInputTokens().findNot(_.isInstanceOf[Token.Trivia], parsed.endTokenIdx, Int.MaxValue) match {
              case Some(close: Token.RightParen) =>
                firstCommentLine(close.start).fold(L.empty) { line =>
                  val trailing = comments(close.start)
                  statementGap(value.pos.endLine, line) + trailing
                }
              case _ => L.empty
            }
          case _ => L.empty
        }
      case _ => L.empty
    }

    private def atom(value: Tree): Layout = {
      val context = value match {
        case _: Term => TreeSyntacticGroup.SimpleExpr1
        case _: Type => TreeSyntacticGroup.SimpleTyp
        case _: Pat => TreeSyntacticGroup.SimplePattern
        case _ => TreeSyntacticGroup.SimpleExpr1
      }
      inContext(context, value)
    }

    private def selectQualifier(value: Term): Layout = expression(value) match {
      case creation: Term.New if creation.init.argClauses.isEmpty =>
        parenthesized(tree(value))
      case _ => inContext(TreeSyntacticGroup.SimpleExpr, value)
    }

    @annotation.tailrec
    private def expressionChain(value: Tree): Boolean = value.parent match {
      case Some(select: Term.Select) if select.qual eq value => expressionChain(select)
      case Some(call: Term.Apply) if call.fun eq value => expressionChain(call)
      case Some(call: Term.ApplyType) if call.fun eq value => expressionChain(call)
      case Some(block: Term.Block) if !(expression(block) eq block) => expressionChain(block)
      case Some(_: Type | _: Pkg | _: Importer | _: Pat) => false
      case Some(parent: Tree.WithPats) if parent.pats.exists(_ eq value) => false
      case Some(parent: CaseTree) if parent.pat eq value => false
      case Some(parent: Enumerator.Assign) if parent.pat eq value => false
      case _ => true
    }

    private def chain(parts: Chain): Layout = chainBody(parts).grouped

    private def chainBody(parts: Chain): Layout = {
      val (head, elements) = chainParts(parts)
      val (prefix, tail) = if (!parts.allowDotBreaks) (elements, Vector.empty)
      else elements.span {
        case ChainStep.Suffix(_) => true
        case ChainStep.Select(_, _) => false
      }
      val leading = head + L.cat(prefix.iterator.map(_.doc(L.empty)))
      if (tail.isEmpty) leading
      else {
        val commented = tail.exists {
          case ChainStep.Select(_, Some(_)) => true
          case _ => false
        }
        val edge = if (commented) L.hardLine else L.lineBreak.prio(dotsPrio)
        val continuation = L.cat(tail.iterator.map(_.doc(edge)))
        val body = if (commented) continuation.hardIndent(2) else continuation.indent(2).prio(dotsPrio)
        leading + body
      }
    }

    private def chainStructure(value: Term): Chain = {
      val suffixes = Vector.newBuilder[Term]
      var base = value
      var scanning = true
      while (scanning) {
        base match {
          case block: Term.Block if !(expression(block) eq block) => base = expression(block)
          case select: Term.Select =>
            suffixes += select
            base = select.qual
          case call: Term.Apply =>
            suffixes += call
            base = call.fun
          case call: Term.ApplyType =>
            suffixes += call
            base = call.fun
          case _ => scanning = false
        }
      }
      Chain(base, suffixes.result(), expressionChain(value))
    }

    private def chainParts(parts: Chain): (Layout, Vector[ChainStep]) = {
      val Chain(base, suffixes, _) = parts
      val baseDoc = suffixes.lastOption match {
        case Some(_: Term.Select) => selectQualifier(base)
        case _ => atom(base)
      }
      val elements = Vector.newBuilder[ChainStep]
      var index = suffixes.length - 1
      while (index >= 0) {
        val suffix = suffixes(index)
        suffix match {
          case select: Term.Select =>
            val leading = comments(select.name.begOffset)
            val name = tree(select.name)
            elements += ChainStep.Select(name, Option.when(leading.nonEmpty)(hardLine + leading + hardLine))
          case call: Term.Apply =>
            elements += ChainStep.Suffix(callArguments(call.argClause).grouped.prio(exprPrio))
          case call: Term.ApplyType => elements += ChainStep.Suffix(tree(call.targClause))
          case _ => throw FormatError.Unsupported(suffix.productPrefix)
        }
        index -= 1
      }
      (baseDoc.grouped.prio(receiverPrio), elements.result())
    }

    private def infixOperand(outer: Member.Infix, inner: Tree): Layout = {
      val leading = leadingComments(inner, lineStart = true)
      val canonical = inner match {
        case term: Term => expression(term)
        case _ => inner
      }
      val body = canonical match {
        case infix: Term.ApplyInfix if outer.isInstanceOf[Term.ApplyInfix] =>
          if (TreeSyntacticGroup.opNeedsParens(outer.op, infix.op, outer.lhs eq inner)) {
            parenthesized(tree(inner))
          } else tree(inner)
        case _ => inContext(syntacticGroup(outer), inner)
      }
      leading + body
    }

    private def infix(value: Term.ApplyInfix): InfixPart = {
      val work = ArrayBuffer[InfixWork](InfixWork.Visit(value))
      val docs = ArrayBuffer.empty[InfixPart]
      def push(doc: Layout): Unit = { docs += InfixPart(doc) }

      while (work.nonEmpty) work.remove(work.length - 1) match {
        case InfixWork.Visit(block: Term.Block) if !(expression(block) eq block) =>
          val leading = leadingComments(block, lineStart = true)
          work += InfixWork.CloseBlock(block, leading)
          work += InfixWork.Visit(block.stats.head.asInstanceOf[Term])
        case InfixWork.Visit(call: Term.ApplyInfix) =>
          val leading = leadingComments(call, lineStart = true)
          work += InfixWork.Operator(call, leading, hardLineCount)
          work += InfixWork.Operand(call, call.lhs)
        case InfixWork.Visit(other) => push(tree(other, lineStart = true))
        case InfixWork.Operand(outer, inner) => expression(inner) match {
          case call: Term.ApplyInfix =>
            val parens = TreeSyntacticGroup.opNeedsParens(outer.op, call.op, outer.lhs eq inner)
            if (parens) work += InfixWork.CloseParens(hardLineCount)
            else if (outer.op.precedence != call.op.precedence) work += InfixWork.CloseGroup
            work += InfixWork.Visit(inner)
          case _ => push(infixOperand(outer, inner))
        }
        case InfixWork.Operator(call, leading, before) =>
          val lhs = docs.remove(docs.length - 1)
          val op = spaced(call.op)
          val types = if (call.targClause.values.isEmpty) L.empty else tree(call.targClause)
          val attached = bracedCall(call.argClause)
          work += InfixWork.Finish(leading, before, commentIndex, lhs, call.op, op + types, attached)
          call.argClause.values match {
            case _ if attached => push(tree(call.argClause))
            case single :: Nil if expression(single).isInstanceOf[Lit.Unit | Term.Tuple] =>
              push(tree(call.argClause))
            case single :: Nil if parenthesizedInfixArgument(call.argClause, single) &&
                expression(single).isInstanceOf[Term.ApplyInfix] =>
              work += InfixWork.CloseArgument(call.argClause, hardLineCount)
              work += InfixWork.Visit(single)
            case single :: Nil if call.argClause.mod.isEmpty && !parenthesizedInfixArgument(call.argClause, single) =>
              work += InfixWork.Operand(call, single)
            case _ => push(tree(call.argClause))
          }
        case InfixWork.Finish(leading, before, beforeComments, lhs, name, operator, attached) =>
          val rhs = docs.remove(docs.length - 1)
          if (attached) push(leading + lhs.doc + operator + rhs.doc)
          else {
            val commented = commentIndex != beforeComments
            if (commented) hardLineCount += 1
            val multiline = lhs.multiline || rhs.multiline || commented ||
              (name.value == "*:" && hardLineCount != before)
            docs += InfixPart(leading + lhs.first, (lhs.rest :+ InfixStep(operator, rhs.first)) ++ rhs.rest,
              multiline)
          }
        case InfixWork.CloseBlock(block, leading) =>
          val contents = docs.remove(docs.length - 1)
          val footer = tokenComments(block, block.endOffset)
          val suffix = if (footer.isEmpty) L.empty else hardLine + footer
          docs += contents.surround(leading, suffix)
        case InfixWork.CloseGroup =>
          push(docs.remove(docs.length - 1).doc)
        case InfixWork.CloseParens(before) =>
          val contents = docs.remove(docs.length - 1).doc
          push(parenthesized(contents, hardLineCount != before))
        case InfixWork.CloseArgument(value, before) =>
          val contents = docs.remove(docs.length - 1).doc
          val footer = tokenComments(value, value.endOffset)
          val body = if (footer.isEmpty) contents else contents + hardLine + footer
          push(parenthesized(body, hardLineCount != before))
      }
      docs.head
    }

    private def openingToken(value: Tree): Option[Token] = value.origin match {
      case parsed: Origin.ParsedPartial if !parsed.isEmpty =>
        Some(parsed.allInputTokens()(parsed.begTokenIdx))
      case _ => None
    }

    private def argumentBlock(block: Term.Block): Boolean =
      openingToken(block).exists {
        case _: Token.LeftBrace => block.stats.headOption.forall(_.begOffset > block.begOffset)
        case _: Token.Colon => true
        case _ => false
      } && argumentClause(block).nonEmpty

    private def lambdaBraceOwner(value: Tree): Option[Term.Block] = value.parent.collect {
      case block: Term.Block if block.stats.lengthCompare(1) == 0 && (block.stats.head eq value) &&
          argumentBlock(block) => block
    }

    private def bracedLambda(value: Tree): Boolean = value match {
      case function: Term.FunctionTerm =>
        lambdaBraceOwner(function).nonEmpty ||
          (argumentClause(function).isEmpty && expression(function.body).isInstanceOf[Term.Block])
      case function: Term.AnonymousFunction =>
        lambdaBraceOwner(function).nonEmpty ||
          (argumentClause(function).isEmpty && expression(function.body).isInstanceOf[Term.Block])
      case function: Term.PolyFunction => lambdaBraceOwner(function).nonEmpty
      case _ => false
    }

    @annotation.tailrec
    private def argumentClause(value: Tree, throughLambda: Boolean = true): Option[Term.ArgClause] = value.parent match {
      case Some(arguments: Term.ArgClause) => Some(arguments)
      case Some(block: Term.Block) => argumentClause(block, throughLambda)
      case Some(assignment: Term.Assign) if assignment.rhs eq value => argumentClause(assignment, throughLambda)
      case Some(ascribed: Term.Ascribe) if ascribed.expr eq value => argumentClause(ascribed, throughLambda)
      case Some(annotated: Term.Annotate) if annotated.expr eq value => argumentClause(annotated, throughLambda)
      case Some(function: Term.FunctionLike) if throughLambda && (function.body eq value) => argumentClause(function)
      case Some(function: Term.AnonymousFunction) if throughLambda && (function.body eq value) => argumentClause(function)
      case _ => None
    }

    private def bracedCall(arguments: Term.ArgClause): Boolean =
      arguments.values match {
        case (_: Term.Block | _: Term.PartialFunction) :: Nil =>
          openingToken(arguments).exists(_.isInstanceOf[Token.LeftBrace | Token.Colon])
        case _ => false
      }

    private def bracedArgumentSpace(argument: Term): Layout = argument match {
      case Term.Block(List(_: Term.FunctionLike | _: Term.AnonymousFunction)) => L.empty
      case _: Term.PartialFunction => L.empty
      case _ => L.space
    }

    private def callArguments(arguments: Term.ArgClause): Layout = {
      if (bracedCall(arguments)) {
        val argument = arguments.values.head
        val beforeLines = hardLineCount
        val beforeComments = commentIndex
        val (head, body, expressionBody) = argument match {
          case Term.Block(List(function: (Term.FunctionTerm | Term.PolyFunction))) =>
            val header = bracedArrowHead(lambdaHeader(function))
            (header, lambdaStatements(function, function.body), Some(function.body))
          case Term.Block(List(function: Term.AnonymousFunction)) =>
            (L.char('{'), lambdaStatements(function, function.body), Some(function.body))
          case block: Term.Block =>
            (L.char('{'), statements(block, block.stats), None)
          case function: Term.PartialFunction => inlineArgumentCase(function) match {
            case Some(branch) =>
              val header = bracedArrowHead(caseHeader(branch) + arrowSuffix)
              (header, caseContents(branch), Some(branch.body))
            case None => (L.char('{'), statements(function, function.cases), None)
          }
          case _ => throw FormatError.Unsupported(argument.productPrefix)
        }
        val footer = tokenComments(arguments, arguments.endOffset)
        val opener = bracedArgumentSpace(argument) + head
        val compact = body.nonEmpty && hardLineCount == beforeLines && commentIndex == beforeComments &&
          expressionBody.exists(value => !expression(value).isInstanceOf[Term.Block])
        if (compact) {
          delimited(opener, body.grouped, L.char('}'), L.line)
        } else {
          val contents = if (footer.isEmpty) body else if (body.isEmpty) footer else body + hardLine + footer
          val block = if (contents.isEmpty) L.empty else (hardLine + contents).hardIndent(2)
          opener + block + hardLine + L.char('}')
        }
      } else arguments.values match {
        case (function: (Term.FunctionTerm | Term.PolyFunction)) :: Nil
            if firstCommentLine(arguments.endOffset).isEmpty =>
          parenthesizedLambda(arguments, function)
        case Nil if arguments.mod.isEmpty && firstCommentLine(arguments.endOffset).isEmpty => emptyParentheses
        case _ => clause(arguments, arguments.values, "(", ")",
          arguments.mod.fold(L.empty)(mod => tree(mod, lineStart = true)))
      }
    }

    private def parenthesizedLambda(arguments: Term.ArgClause, function: Term.FunctionTerm | Term.PolyFunction): Layout = {
      val openerPrio = 0
      val arrowPrio = 1
      val before = hardLineCount
      val modifier = arguments.mod.fold(L.empty)(mod => tree(mod, lineStart = true) + L.space)
      val header = modifier + lambdaHeader(function).grouped
      val beforeBody = hardLineCount
      val body = lambdaBody(function).grouped
      val tail = if (body.isEmpty) L.empty
      else if (hardLineCount != beforeBody) hardContinuation(body)
      else continuation(body, arrowPrio)
      val close = if (hardLineCount != before) hardLine
      else if (tail.isEmpty) L.lineBreak.prio(openerPrio)
      else L.lineBreakOn(openerPrio, arrowPrio)
      val contents = (L.lineBreak.prio(openerPrio) + header + tail).indent(2).prio(openerPrio)
      (L.char('(') + contents + close + L.char(')')).grouped
    }

    private def parenthesizedInfixArgument(arguments: Term.ArgClause, value: Term): Boolean =
      arguments.begOffset < value.begOffset && openingToken(arguments).exists(_.isInstanceOf[Token.LeftParen])

    private def renderArgumentBlock(block: Term.Block): Layout = block.stats match {
      case (function: (Term.FunctionLike | Term.AnonymousFunction)) :: Nil => tree(function)
      case (_: Term) :: Nil if argumentClause(block, throughLambda = false).isEmpty =>
        val before = hardLineCount
        val beforeComments = commentIndex
        val contents = statements(block, block.stats)
        if (hardLineCount != before || commentIndex != beforeComments) braces(contents)
        else delimited(L.char('{'), contents, L.char('}'), L.line)
      case _ => braces(statements(block, block.stats))
    }

    private def packageNeedsBraces(pkg: Pkg): Boolean = {
      @annotation.tailrec
      def solePackage(tree: Tree): Boolean = tree.parent match {
        case Some(body: Pkg.Body) if body.stats.lengthCompare(1) == 0 => solePackage(body)
        case Some(parent: Pkg) => solePackage(parent)
        case Some(source: Source) => source.stats.lengthCompare(1) == 0
        case _ => false
      }
      !solePackage(pkg)
    }

    private def lambda(function: Term.FunctionTerm): Layout = {
      val braced = bracedLambda(function)
      arrowBody(lambdaHeader(function), braced) {
        if (braced) lambdaStatements(function, function.body)
        else lambdaBody(function)
      }
    }

    private def lambdaHeader(value: Term.FunctionTerm | Term.PolyFunction): Layout = value match {
      case function: Term.FunctionTerm =>
        val parameters = if (function.paramClause.values.lengthCompare(1) == 0) {
          val parameter = function.paramClause.values.head
          if (function.paramClause.mod.isEmpty && parameter.decltpe.isEmpty) tree(parameter, lineStart = true)
          else if (function.paramClause.mod.exists(_.isInstanceOf[Mod.Implicit])) {
            val keyword = function.paramClause.mod.map(tree(_, lineStart = true)).getOrElse(L.empty)
            keyword + spaced(parameter)
          } else tree(function.paramClause, lineStart = true)
        } else tree(function.paramClause, lineStart = true)
        val arrow = if (function.isInstanceOf[Term.ContextFunction]) " ?=>" else " =>"
        parameters + L.text(arrow)
      case function: Term.PolyFunction =>
        tree(function.tparamClause, lineStart = true) + arrowSuffix
    }

    @annotation.tailrec
    private def insideArgumentBraces(value: Tree): Boolean = value.parent match {
      case Some(block: Term.Block) => argumentBlock(block)
      case Some(function: Term.FunctionLike) if function.body eq value => insideArgumentBraces(function)
      case _ => false
    }

    private def lambdaBody(function: Term.FunctionLike): Layout = function.body match {
      case block: Term.Block if !argumentBlock(block) && insideArgumentBraces(function) =>
        blockContents(block)
      case body => tree(body, lineStart = true)
    }

    @annotation.tailrec
    private def lambdaContainer(value: Tree): Tree = value.parent match {
      case Some(block: Term.Block) if block.stats.lengthCompare(1) == 0 && (block.stats.head eq value) =>
        if (argumentBlock(block)) block else lambdaContainer(block)
      case _ => value
    }

    private def lambdaStatements(function: Term, body: Term): Layout = {
      val values = body match {
        case block: Term.Block if block.stats.isEmpty && !argumentBlock(block) => Vector.empty
        case _ => Vector(body)
      }
      statements(lambdaContainer(function), values, value => value match {
        case block: Term.Block if argumentBlock(block) => tree(block, lineStart = true)
        case _ if function.isInstanceOf[Term.PolyFunction] => tree(value, lineStart = true)
        case _ => blockContents(value)
      })
    }

    private def caseHeader(branch: Case): Layout = {
      val pattern = spaced(branch.pat)
      val condition = branch.cond.map(value =>
        spaced(value, tree => inContext(TreeSyntacticGroup.PostfixExpr, tree)))
      val guard = condition.fold(L.empty)(doc => L.text(" if") + doc)
      L.text("case") + pattern + guard
    }

    private def caseContents(branch: Case): Layout = {
      val body = tree(branch.body, lineStart = true)
      val argument = branch.parent.collect {
        case function: Term.PartialFunction if function.cases.lengthCompare(1) == 0 &&
            argumentClause(function).nonEmpty => function
      }
      branch.origin match {
        case parsed: Origin.ParsedPartial if commentIndex < commentTokens.length =>
          parsed.allInputTokens().findNot(_.isInstanceOf[Token.Trivia], parsed.endTokenIdx, Int.MaxValue) match {
            case Some(boundary: (Token.KwCase | Token.RightBrace | Token.EOF)) =>
              val endOffset = argument.fold(boundary.start)(_.endOffset)
              var end = commentIndex
              while (end < commentTokens.length && commentTokens(end).end <= endOffset) end += 1
              if (end == commentIndex) body
              else {
                val trailing = comments(commentTokens(end - 1).end)
                val gap = if (body.isEmpty) L.empty else hardLine
                body + gap + trailing
              }
            case _ => body
          }
        case _ => body
      }
    }

    private def inlineArgumentCase(function: Term.PartialFunction): Option[Case] = function.cases match {
      case branch :: Nil if argumentClause(function).nonEmpty && firstCommentLine(branch.begOffset).isEmpty &&
          !branch.body.isInstanceOf[Term.SubMatch] => Some(branch)
      case _ => None
    }

    private def caseArgument(branch: Case): Layout =
      arrowBody(caseHeader(branch) + arrowSuffix, braced = true) {
        caseContents(branch)
      }

    @annotation.tailrec
    private def caseBodyBlock(value: Tree): Boolean = value.parent match {
      case Some(branch: Case) => branch.body eq value
      case Some(parent: Term.Block) if parent.stats.lengthCompare(1) == 0 &&
          (parent.stats.head eq value) => caseBodyBlock(parent)
      case _ => false
    }

    private def canOmitEmptyBody(body: Template.Body): Boolean =
      body.selfOpt.isEmpty && body.stats.isEmpty && body.parent.exists {
        case template: Template => template.parent.exists {
          case _: Defn.Class | _: Defn.Trait | _: Defn.Object => true
          case _ => false
        }
        case _ => false
      }

    private def elseBody(value: Term): Layout = expression(value) match {
      case conditional: Term.If if !blockHasFooter(value, conditional) => tree(value)
      case _ => requiredBlock(value)
    }

    private def modifiers(values: Iterable[Mod], suffix: Layout = L.space): Layout = {
      val iterator = values.iterator
      if (!iterator.hasNext) L.empty
      else tree(iterator.next()) + L.cat(iterator.map(spaced(_)).toVector) + suffix
    }

    private def givenUsesArrows(groups: Iterable[Member.ParamClauseGroup]): Boolean = {
      val iterator = groups.iterator
      if (!iterator.hasNext) false
      else {
        val first = iterator.next()
        iterator.hasNext || first.paramClauses.exists(_.mod.isEmpty)
      }
    }

    private def givenSignature(mods: Iterable[Mod], name: Name, groups: Iterable[Member.ParamClauseGroup],
        result: Tree): Layout = {
      val prefix = modifiers(mods, L.empty)
      val first = if (name.value.nonEmpty) name else groups.headOption.getOrElse(result match {
        case template: Template => template.inits.headOption.getOrElse(template)
        case _ => result
      })
      val leading = comments(first.begOffset, separate = true)
      val label = tree(name)
      val arrows = givenUsesArrows(groups)
      val parameters = if (arrows) {
        val docs = groups.iterator.map { group =>
          val types = tree(group.tparamClause)
          val terms = group.paramClauses.iterator.map { parameters =>
            clause(parameters, parameters.values, "(", ")")
          }.toVector
          L.intercalate(functionArrow, (types +: terms).filter(_.nonEmpty))
        }.toVector
        L.intercalate(functionArrow, docs) + L.text(" =>")
      } else L.cat(groups.iterator.map(tree(_)).toVector)
      val signature = label + parameters
      val header = if (arrows) (if (label.isEmpty) L.empty else label + L.text(": ")) + parameters
      else signature + (if (signature.isEmpty) L.empty else L.char(':'))
      val body = spaced(result, value => value match {
        case _: Type.TypedParam | _: Type.FunctionLikeType | _: Type.ApplyInfix |
            _: Type.Refine | _: Type.Match | _: Type.Lambda | _: Type.PolyFunction =>
          parenthesized(tree(value, lineStart = true))
        case _ => syntax(value)
      })
      prefix + (if (prefix.isEmpty) L.empty else if (leading.nonEmpty) hardLine else L.space) +
        leading + L.text("given") + (if (header.isEmpty) L.empty else L.space + header) + body
    }

    private def interpolationArgument(value: Tree): Layout = {
      val before = hardLineCount
      val beforeComments = commentIndex
      val contents = value match {
        case block: Term.Block => statements(block, block.stats)
        case _ => tree(value)
      }
      val trailingLineComment = commentIndex > beforeComments &&
        commentTokens(commentIndex - 1).text.startsWith("//")
      if (hardLineCount != before || trailingLineComment) braces(contents)
      else delimited(L.char('{'), contents, L.char('}'))
    }

    private def literalParts(parts: Iterable[Lit], arguments: Iterable[Tree], interpolated: Boolean,
        stripMargin: Boolean = false): Layout = {
      val expressions = arguments.iterator.map { argument =>
        if (interpolated) interpolationArgument(argument)
        else argument match {
          case term: Term => requiredBlock(term)
          case pattern => braces(tree(pattern))
        }
      }.toVector
      val docs = ArrayBuffer.empty[Layout]
      val iterator = parts.iterator
      var index = 0
      while (iterator.hasNext) {
        val text = iterator.next().value.toString
        val escaped = if (interpolated) text.replace("$", "$$") else text
        val splice = if (index < expressions.length) {
          (if (interpolated) L.char('$') else L.empty) + expressions(index)
        } else L.empty
        docs += (if (stripMargin) marginText(escaped) else verbatim(escaped)) + splice
        index += 1
      }
      L.cat(docs)
    }

    private def syntax(value: Tree): Layout = value match {
      case _: Term.Anonymous | _: Type.AnonymousName => L.empty
      case name: Name => L.text(LeafPrinter.name(name))
      case literal: Lit =>
        val text = LeafPrinter.literal(literal)
        if (text.startsWith("\"\"\"") && hasStripMargin(literal)) {
          marginText(text).hardIndent(if (text.startsWith("\"\"\"|")) 3 else 2).aligned
        } else verbatim(text)
      case _: Term => termSyntax(value)
      case _: Type => typeSyntax(value)
      case _: Pat => patternSyntax(value)
      case _ => compoundSyntax(value)
    }

    private def termSyntax(value: Tree): Layout = value match {
      case block: Term.Block if argumentBlock(block) => renderArgumentBlock(block)
      case block: Term.Block if bracedLambda(expression(block)) &&
          expression(block).isInstanceOf[Term.AnonymousFunction | Term.FunctionTerm | Term.PolyFunction |
            Term.PartialFunction] => tree(expression(block))
      case block: Term.Block if !(expression(block) eq block) =>
        statements(block, block.stats)
      case block: Term.Block if caseBodyBlock(block) => statements(block, block.stats)
      case block: Term.Block => braces(statements(block, block.stats))
      case call: (Term.Apply | Term.ApplyType | Term.Select) => chain(chainStructure(call))
      case call: Term.ApplyInfix => infix(call).doc
      case unary: Term.ApplyUnary => {
        val op = tree(unary.op)
        val leading = leadingComments(unary.arg, lineStart = true)
        val argument = if (leading.isEmpty) inContext(TreeSyntacticGroup.SimpleExpr, unary.arg)
        else parenthesized(leading + tree(unary.arg, lineStart = true), multiline = true)
        op + argument
      }
      case function: Term.Function => lambda(function)
      case tuple: Term.Tuple => clause(tuple, tuple.args, "(", ")")
      case assignment: Term.Assign => {
        val lhs = tree(assignment.lhs)
        val named = assignment.lhs.isInstanceOf[Term.Name] && assignment.parent.exists(_.isInstanceOf[Term.ArgClause])
        val rhs = assignmentBody(assignment.rhs, callEqualsPrio = if (named) namedArgEqualsPrio else equalsPrio)
        lhs + rhs
      }
      case returning: Term.Return =>
        if (returning.expr.isInstanceOf[Lit.Unit] && returning.expr.begOffset == returning.expr.endOffset) {
          L.text("return")
        } else {
          val leading = leadingComments(returning.expr, lineStart = true)
          if (leading.isEmpty) L.text("return") + spaced(returning.expr)
          else L.text("return ") + parenthesized(
            leading + tree(returning.expr, lineStart = true), multiline = true)
        }
      case throwing: Term.Throw => L.text("throw") + spaced(throwing.expr)
      case ascribed: Term.Ascribe => {
        val expression = inContext(TreeSyntacticGroup.PostfixExpr, ascribed.expr)
        val tpe = spaced(ascribed.tpe)
        expression + L.char(':') + tpe
      }
      case annotated: Term.Annotate => {
        val expression = inContext(TreeSyntacticGroup.PostfixExpr, annotated.expr)
        val annotations = annotated.annots.iterator.map(spaced(_)).toVector
        expression + L.char(':') + L.cat(annotations)
      }
      case anonymous: Term.AnonymousFunction if bracedLambda(anonymous) => {
        val before = hardLineCount
        val beforeComments = commentIndex
        val body = lambdaStatements(anonymous, anonymous.body)
        val multiline = hardLineCount != before ||
          (commentIndex > beforeComments && commentTokens(commentIndex - 1).text.startsWith("//"))
        if (multiline) braces(body)
        else delimited(L.char('{'), body, L.char('}'), L.line)
      }
      case anonymous: Term.AnonymousFunction => tree(anonymous.body)
      case function: Term.ContextFunction => lambda(function)
      case lambda: Term.PolyFunction => {
        val braced = bracedLambda(lambda)
        arrowBody(lambdaHeader(lambda), braced) {
          if (braced) lambdaStatements(lambda, lambda.body)
          else lambdaBody(lambda)
        }
      }
      case function: Term.PartialFunction =>
        inlineArgumentCase(function).fold(braces(statements(function, function.cases)))(caseArgument(_))
      case loop: Term.For => {
        val enumerators = tree(loop.enumsBlock)
        val body = requiredBlock(loop.body)
        L.text("for ") + enumerators + L.space + body
      }
      case loop: Term.ForYield => {
        val enumerators = tree(loop.enumsBlock)
        val canonical = expression(loop.body)
        val body = if (canonical.isInstanceOf[Term.Block] || blockHasFooter(loop.body, canonical)) {
          L.space + requiredBlock(loop.body)
        } else {
          val leading = leadingComments(loop.body, lineStart = true)
          val expr = inContext(TreeSyntacticGroup.Expr, loop.body)
          if (leading.nonEmpty) hardContinuation(leading + expr)
          else continuation(expr).grouped
        }
        L.text("for ") + enumerators + L.text(" yield") + body
      }
      case creation: Term.New => L.text("new") + spaced(creation.init)
      case creation: Term.NewAnonymous => L.text("new") + spaced(creation.templ)
      case self: Term.This => {
        val qualifier = tree(self.qual)
        (if (qualifier.isEmpty) L.empty else qualifier + L.char('.')) + L.text("this")
      }
      case parent: Term.Super => {
        val qualifier = tree(parent.thisp)
        val mixin = tree(parent.superp)
        (if (qualifier.isEmpty) L.empty else qualifier + L.char('.')) +
        L.text("super") + (if (mixin.isEmpty) L.empty else L.char('[') + mixin + L.char(']'))
      }
      case _: Term.Placeholder => L.char('_')
      case repeated: Term.Repeated => atom(repeated.expr) + L.char('*')
      case eta: Term.Eta => atom(eta.expr) + L.text(" _")
      case loop: Term.While => {
        val condition = controlCondition(loop.expr, "do")
        val body = requiredBlock(loop.body)
        L.text("while") + condition + L.space + body
      }
      case loop: Term.Do => {
        val body = requiredBlock(loop.body)
        val condition = parenthesized(tree(loop.expr, lineStart = true))
        L.text("do ") + body + L.text(" while ") + condition
      }
      case _: Term.EndMarker => L.empty
      case interpolation: Term.Interpolate => {
        val prefix = tree(interpolation.prefix)
        val quote = interpolation.tokens.collectFirst {
          case start: Token.Interpolation.Start => start.text
        }.getOrElse("\"")
        val stripMargin = quote == "\"\"\"" && hasStripMargin(interpolation) && canAlignMargins(interpolation)
        val contents = literalParts(interpolation.parts, interpolation.args, interpolated = true,
          stripMargin = stripMargin)
        val body = L.text(quote) + contents + L.text(quote)
        prefix + (if (stripMargin) {
          body.hardIndent(if (interpolation.parts.head.value.toString.startsWith("|")) 3 else 2).aligned
        } else body)
      }
      case xml: Term.Xml => literalParts(xml.parts, xml.args, interpolated = false)
      case conditional: Term.If => {
        val mods = modifiers(conditional.mods)
        val condition = controlCondition(conditional.cond, "then")
        val thenBranch = requiredBlock(conditional.thenp)
        val elseBranch = if (
          conditional.elsep.isInstanceOf[Lit.Unit] &&
          conditional.elsep.begOffset == conditional.elsep.endOffset
        ) {
          L.empty
        } else L.text(" else") + spaced(conditional.elsep,
          _ => elseBody(conditional.elsep))
        mods + L.text("if") + condition + L.space + thenBranch + elseBranch
      }
      case matching: Term.Match => {
        val mods = modifiers(matching.mods)
        val expression = inContext(TreeSyntacticGroup.PostfixExpr, matching.expr)
        val cases = tree(matching.casesBlock)
        mods + expression + L.text(" match ") + cases
      }
      case matching: Term.SelectMatch => {
        val mods = modifiers(matching.mods)
        val expression = inContext(TreeSyntacticGroup.SimpleExpr, matching.expr)
        val cases = tree(matching.casesBlock)
        mods + expression + L.text(".match ") + cases
      }
      case select: Term.SelectPostfix => {
        val commented = firstCommentLine(select.name.begOffset).nonEmpty
        val qualifier = if (commented) parenthesized {
          val body = atom(select.qual)
          val footer = comments(select.name.begOffset)
          body + (if (footer.isEmpty) L.empty else hardLine + footer)
        } else atom(select.qual)
        val name = tree(select.name)
        qualifier + L.space + name
      }
      case quote: Term.QuotedMacroExpr => L.char('\'') + tree(quote.body)
      case quote: Term.QuotedMacroType =>
        delimited(L.text("'["), tree(quote.tpe), L.char(']'))
      case splice: Term.SplicedMacroExpr => L.char('$') + tree(splice.body)
      case splice: Term.SplicedMacroPat =>
        L.text("${") + tree(splice.pat) + L.char('}')
      case matching: Term.SubMatch => {
        val mods = modifiers(matching.mods)
        val expression = inContext(TreeSyntacticGroup.PostfixExpr, matching.expr)
        val cases = tree(matching.casesBlock)
        mods + expression + L.text(" match ") + cases

      }
      case _ => compoundSyntax(value)
    }

    private def typeSyntax(value: Tree): Layout = value match {
      case applied: Type.Apply => {
        val fun = atom(applied.tpe)
        val arguments = tree(applied.argClause)
        fun + arguments
      }
      case select: Type.Select => {
        val qualifier = atom(select.qual)
        val name = tree(select.name)
        qualifier + L.char('.') + name
      }
      case tuple: Type.Tuple => clause(tuple, tuple.args, "(", ")")
      case function: Type.Function => {
        val parameters = tree(function.paramClause)
        val result = spaced(function.res)
        parameters + L.text(" =>") + result
      }
      case tpe: Type.ApplyInfix => {
        val lhs = infixOperand(tpe, tpe.lhs)
        val op = spaced(tpe.op)
        val rhs = spaced(tpe.rhs, value => infixOperand(tpe, value))
        lhs + op + rhs
      }
      case tpe: Type.Wildcard => L.char('?') + tree(tpe.bounds)
      case tpe: Type.AnonymousLambda => tree(tpe.tpe)
      case tpe: Type.AnonymousParam =>
        tpe.variant.fold(L.empty)(tree(_)) + L.char('*')
      case tpe: Type.BoundsAlias => {
        val bound = tree(tpe.bounds)
        val name = spaced(tpe.name)
        bound + L.text(" as") + name
      }
      case tpe: Type.ByName => L.text("=>") + spaced(tpe.tpe)
      case tpe: Type.ContextFunction => {
        val parameters = tree(tpe.paramClause)
        val result = spaced(tpe.res)
        parameters + L.text(" ?=>") + result
      }
      case tpe: Type.Repeated => atom(tpe.tpe) + L.char('*')
      case tpe: Type.Singleton => tree(tpe.ref) + L.text(".type")
      case tpe: Type.Var => tree(tpe.name)
      case tpe: Type.Annotate => {
        val value = atom(tpe.tpe)
        val annotations = tpe.annots.iterator.map(spaced(_)).toVector
        value + L.cat(annotations)
      }
      case tpe: Type.TypedParam => {
        val mods = modifiers(tpe.mods)
        val name = tree(tpe.name)
        val value = spaced(tpe.typ)
        mods + name + L.char(':') + value
      }
      case _: Type.PatWildcard => L.char('_')
      case projected: Type.Project => {
        val qualifier = atom(projected.qual)
        val name = tree(projected.name)
        qualifier + L.char('#') + name
      }
      case compound: Type.With => {
        val lhs = inContext(TreeSyntacticGroup.WithTyp, compound.lhs)
        val rhs = spaced(compound.rhs, value => inContext(TreeSyntacticGroup.WithTyp, value))
        lhs + L.text(" with") + rhs
      }
      case refinement: Type.Refine => {
        val base = refinement.tpe.map(inContext(TreeSyntacticGroup.WithTyp, _))
        val body = tree(refinement.body)
        base.fold(L.empty)(_ + L.space) + body
      }
      case lambda: Type.Lambda => {
        val parameters = tree(lambda.tparamClause)
        val result = spaced(lambda.tpe)
        parameters + L.text(" =>>") + result
      }
      case function: Type.PolyFunction => {
        val parameters = tree(function.tparamClause)
        val result = spaced(function.tpe)
        parameters + L.text(" =>") + result
      }
      case function: Type.PureFunction => {
        val parameters = tree(function.paramClause)
        val result = spaced(function.res)
        parameters + L.text(" ->") + result
      }
      case function: Type.PureContextFunction => {
        val parameters = tree(function.paramClause)
        val result = spaced(function.res)
        parameters + L.text(" ?->") + result
      }
      case byName: Type.PureByName => L.text("->") + spaced(byName.tpe)
      case argument: Type.FunctionArg => {
        val mods = modifiers(argument.mods)
        val tpe = tree(argument.tpe)
        mods + tpe
      }
      case assignment: Type.Assign => {
        val name = tree(assignment.name)
        val rhs = assignmentBody(assignment.rhs, allowBreak = false)
        name + rhs
      }
      case matching: Type.Match => {
        val tpe = inContext(TreeSyntacticGroup.AnyInfixTyp, matching.tpe)
        val cases = tree(matching.casesBlock)
        tpe + L.text(" match ") + cases
      }
      case block: Type.Block => {
        val definitions = block.typeDefs.iterator.map(tree(_)).toVector
        val result = tree(block.tpe)
        // Newlines inside quoted type brackets cannot separate these aliases.
        L.intercalate(L.text("; "), definitions :+ result)
      }
      case capturing: Type.Capturing => {
        val captures = tree(capturing.caps)
        val body = capturing.tpe match {
          case function: Type.ParamFunctionType => {
              val parameters = tree(function.paramClause)
              val result = spaced(function.res)
              val arrow = function match {
                case _: Type.Function => "=>"
                case _: Type.ContextFunction => "?=>"
                case _: Type.PureFunction => "->"
                case _: Type.PureContextFunction => "?->"
              }
              parameters + L.space + L.text(arrow) + captures + result
            }
          case byName: Type.ByNameType => {
              val result = spaced(byName.res)
              val arrow = byName match {
                case _: Type.ByName => "=>"
                case _: Type.PureByName => "->"
              }
              L.text(arrow) + captures + result
            }
          case tpe => atom(tpe) + L.char('^') + captures
        }
        body
      }
      case macroType: Type.Macro => tree(macroType.body)
      case _ => compoundSyntax(value)
    }

    private def patternSyntax(value: Tree): Layout = value match {
      case pattern: Pat.Var => tree(pattern.name)
      case _: Pat.Wildcard => L.char('_')
      case pattern: Pat.Tuple => clause(pattern, pattern.args, "(", ")")
      case pattern: Pat.Typed => {
        val lhs = inContext(TreeSyntacticGroup.SimplePattern, pattern.lhs)
        val rhs = spaced(pattern.rhs, value => inContext(TreeSyntacticGroup.RefineTyp, value))
        lhs + L.char(':') + rhs
      }
      case pattern: Pat.Extract => {
        val fun = atom(pattern.fun)
        val arguments = tree(pattern.argClause)
        fun + arguments
      }
      case pattern: Pat.ExtractInfix => {
        val commented = firstCommentLine(pattern.endOffset).nonEmpty
        val lhs = infixOperand(pattern, pattern.lhs)
        val op = spaced(pattern.op)
        val rhs = pattern.argClause.values match {
          case (_: Lit.Unit | _: Pat.Tuple) :: Nil => spaced(pattern.argClause)
          case single :: Nil => spaced(single, value => infixOperand(pattern, value))
          case _ => spaced(pattern.argClause)
        }
        val contents = lhs + op + rhs
        if (commented) parenthesized(contents, multiline = true) else contents
      }
      case pattern: Pat.Bind => {
        val lhs = inContext(TreeSyntacticGroup.SimplePattern, pattern.lhs)
        val rhs = spaced(pattern.rhs, value => inContext(TreeSyntacticGroup.AnyPattern3, value))
        lhs + L.text(" @") + rhs
      }
      case pattern: Pat.Alternative => {
        val lhs = inContext(TreeSyntacticGroup.Pattern, pattern.lhs)
        val rhs = spaced(pattern.rhs, value => inContext(TreeSyntacticGroup.Pattern, value))
        lhs + L.text(" |") + rhs
      }
      case pattern: Pat.Given => L.text("given") + spaced(pattern.tpe)
      case _: Pat.SeqWildcard => L.text("_*")
      case repeated: Pat.Repeated => tree(repeated.name) + L.char('*')
      case assignment: Pat.Assign => {
        val name = tree(assignment.name)
        val rhs = assignmentBody(assignment.rhs, allowBreak = false)
        name + rhs
      }
      case macroPattern: Pat.Macro => tree(macroPattern.body)
      case interpolation: Pat.Interpolate => {
        val prefix = tree(interpolation.prefix)
        val contents = literalParts(interpolation.parts, interpolation.args, interpolated = true)
        val quote = interpolation.tokens.collectFirst {
          case start: Token.Interpolation.Start => start.text
        }.getOrElse("\"")
        prefix + L.text(quote) + contents + L.text(quote)
      }
      case xml: Pat.Xml => literalParts(xml.parts, xml.args, interpolated = false)

      case _ => compoundSyntax(value)
    }

    private def compoundSyntax(value: Tree): Layout = value match {
      case source: Source => statements(source, source.stats)
      case pkg: Pkg => {
        val name = spaced(pkg.ref)
        val comment = firstCommentLine(pkg.body.stats.headOption.fold(pkg.body.endOffset)(_.begOffset))
        val firstLine = comment.orElse(pkg.body.stats.headOption.map(_.pos.startLine)).getOrElse(pkg.ref.pos.endLine)
        val body = tree(pkg.body)
        val separator = if (body.isEmpty) L.empty
        else if (packageNeedsBraces(pkg)) L.space
        else if (comment.nonEmpty) hardLine else statementGap(pkg.ref.pos.endLine, firstLine)
        L.text("package") + name + separator + body
      }
      case body: Pkg.Body if body.parent.exists {
            case pkg: Pkg => !packageNeedsBraces(pkg)
            case _ => false
          } => statements(body, body.stats)
      case body: Pkg.Body => braces(statements(body, body.stats))
      case obj: Defn.Object => {
        val mods = modifiers(obj.mods)
        val name = spaced(obj.name)
        val body = templateSuffix(obj.templ)
        mods + L.text("object") + name + body
      }
      case template: Template
          if template.earlyClause.isEmpty && template.inits.isEmpty && template.derives.isEmpty =>
        tree(template.body)
      case body: Template.Body if canOmitEmptyBody(body) &&
          (body.begOffset == body.endOffset || firstCommentLine(body.endOffset).isEmpty) => L.empty
      case body: Template.Body if body.selfOpt.isEmpty =>
        braces(statements(body, body.stats))
      case definition: Defn.Val => {
        val mods = modifiers(definition.mods)
        val patterns = definition.pats.iterator.map(spaced(_).prio(1)).toVector
        val tpe = definition.decltpe.map(value => L.char(':') + spaced(value))
        val header = mods + L.text("val") + L.intercalate(L.comma, patterns) + tpe.getOrElse(L.empty)
        header + assignmentBody(definition.rhs)
      }
      case definition: Defn.Def => {
        val mods = modifiers(definition.mods)
        val signature = methodSignature(definition.name, definition.paramClauseGroups, definition.decltpe)
        val header = mods + L.text("def") + signature
        val body = assignmentBody(definition.body).grouped.prio(2)
        (header + body).grouped
      }
      case group: Member.ParamClauseGroup => {
        val types = tree(group.tparamClause)
        val parameters = group.paramClauses.iterator.map(tree(_)).toVector
        types + L.cat(parameters)
      }
      case parameters: Type.ParamClause if parameters.values.isEmpty => L.empty
      case parameters: Type.ParamClause => clause(parameters, parameters.values, "[", "]")
      case parameter: Type.Param => {
        val mods = modifiers(parameter.mods)
        val name = tree(parameter.name)
        val parameters = tree(parameter.tparamClause)
        val bounds = tree(parameter.bounds)
        mods + name + parameters + bounds
      }
      case bounds: Type.Bounds if bounds.view.isEmpty => {
        val lower = bounds.lo.map(spaced(_))
        val upper = bounds.hi.map(spaced(_))
        val context = bounds.context.iterator.map(spaced(_)).toVector
        lower.fold(L.empty)(L.text(" >:") + _) +
        upper.fold(L.empty)(L.text(" <:") + _) +
        L.cat(context.map(L.char(':') + _))
      }
      case parameters: Term.ParamClause => {
        val caseFields = parameters.values.lengthCompare(1) > 0 && parameters.parent.exists {
          case constructor: Ctor.Primary =>
            constructor.paramClauses.headOption.exists(_ eq parameters) && constructor.parent.exists {
              case definition: Defn.Class => definition.mods.exists(_.isInstanceOf[Mod.Case])
              case _ => false
            }
          case _ => false
        }
        clause(parameters, parameters.values, "(", ")",
          parameters.mod.fold(L.empty)(mod => tree(mod, lineStart = true)),
          forceMultiline = caseFields)
      }
      case parameter: Term.Param => {
        val mods = modifiers(parameter.mods.iterator.filterNot(_.isInstanceOf[Mod.ParamsType]).toVector)
        val name = tree(parameter.name)
        val tpe = parameter.decltpe.map(value =>
          if (parameter.name.value.isEmpty) tree(value) else L.char(':') + spaced(value))
        val default = parameter.default.map(assignmentBody(_))
        mods + name + tpe.getOrElse(L.empty) + default.getOrElse(L.empty)
      }
      case arguments: Term.ArgClause =>
        callArguments(arguments)
      case arguments: Type.ArgClause => clause(arguments, arguments.values, "[", "]")
      case cases: Term.CasesBlock => braces(statements(cases, cases.cases))
      case branch: Case => {
        val header = caseHeader(branch)
        if (branch.body.isInstanceOf[Term.SubMatch]) {
          header + L.text(" if ") + tree(branch.body)
        } else arrowBody(header + arrowSuffix)(caseContents(branch))
      }
      case parameters: Type.FuncParamClause => parameters.values match {
          case single :: Nil if !single.isInstanceOf[Type.Tuple] &&
              !single.isInstanceOf[Type.ByNameType] && !single.isInstanceOf[Type.FunctionParamOrArg] &&
              !single.isInstanceOf[Type.ParamFunctionType] && !single.isInstanceOf[Type.PolyFunction] =>
            tree(single)
          case _ => clause(parameters, parameters.values, "(", ")")
        }
      case imported: Import => {
        val docs = imported.importers.iterator.map(spaced(_)).toVector
        L.text("import") + L.intercalate(L.comma, docs)
      }
      case importer: Importer => {
        val qualifier = tree(importer.ref)
        val selections = importer.importees match {
          case (single: Importee.Name) :: Nil => tree(single)
          case (single: Importee.Wildcard) :: Nil => tree(single)
          case _ => clause(importer, importer.importees, "{", "}")
        }
        qualifier + L.char('.') + selections
      }
      case selection: Importee.Name => tree(selection.name)
      case _: Importee.Wildcard => L.char('*')
      case rename: Importee.Rename => {
        val name = tree(rename.name)
        val renamed = spaced(rename.rename)
        name + L.text(" as") + renamed
      }
      case unimport: Importee.Unimport => tree(unimport.name) + L.text(" as _")
      case _: Importee.GivenAll => L.text("given")
      case imported: Importee.Given => L.text("given") + spaced(imported.tpe)
      case _: Mod.Final => L.text("final")
      case _: Mod.Lazy => L.text("lazy")
      case _: Mod.Override => L.text("override")
      case _: Mod.Inline => L.text("inline")
      case _: Mod.Transparent => L.text("transparent")
      case _: Mod.Implicit => L.text("implicit")
      case _: Mod.Using => L.text("using")
      case _: Mod.Covariant => L.char('+')
      case _: Mod.Contravariant => L.char('-')
      case modifier: Mod.Private => {
        val within = tree(modifier.within)
        L.text("private") + (if (within.isEmpty) L.empty else L.char('[') + within + L.char(']'))
      }
      case modifier: Mod.Protected => {
        val within = tree(modifier.within)
        L.text("protected") + (if (within.isEmpty) L.empty else L.char('[') + within + L.char(']'))
      }
      case definition: (Defn.Class | Defn.Trait | Defn.Enum) => {
        val mods = modifiers(definition.mods)
        val name = spaced(definition.name)
        val parameters = tree(definition.tparamClause)
        val constructor = tree(definition.ctor)
        val template = templateSuffix(definition.templ)
        val keyword = definition match {
          case _: Defn.Class => "class"
          case _: Defn.Trait => "trait"
          case _: Defn.Enum => "enum"
        }
        mods + L.text(keyword) + name + parameters + constructor + template
      }
      case definition: Defn.EnumCase => {
        val mods = modifiers(definition.mods)
        val name = spaced(definition.name)
        val parameters = tree(definition.tparamClause)
        val constructor = tree(definition.ctor)
        val parents = if (definition.inits.isEmpty) L.empty else arrowTail(2) {
          val values = definition.inits.iterator.map(spaced(_)).toVector
          L.text("extends") + L.intercalate(L.text(" with"), values)
        }
        mods + L.text("case") + name + parameters + constructor + parents
      }
      case definition: Defn.RepeatedEnumCase => {
        val mods = modifiers(definition.mods)
        val names = definition.cases.iterator.map(spaced(_)).toVector
        mods + L.text("case") + L.intercalate(L.comma, names)
      }
      case definition: Defn.Given => {
        givenSignature(definition.mods, definition.name, definition.paramClauseGroups, definition.templ)
      }
      case definition: Defn.GivenAlias => {
        val signature = givenSignature(definition.mods, definition.name, definition.paramClauseGroups,
          definition.decltpe)
        signature + assignmentBody(definition.body)
      }
      case definition: Defn.ExtensionGroup => {
        val parameters = definition.paramClauseGroup.map(tree(_))
        val body = definition.body match {
          case block: Term.Block => tree(block)
          case block: Stat.Block => tree(block)
          case stat => braces(statements(definition, Vector(stat)))
        }
        L.text("extension ") + parameters.getOrElse(L.empty) + L.space + body
      }
      case definition: Defn.Type => {
        val mods = modifiers(definition.mods)
        val name = spaced(definition.name)
        val parameters = tree(definition.tparamClause)
        val bounds = tree(definition.bounds)
        val body = assignmentBody(definition.body)
        mods + L.text("type") + name + parameters + bounds + body
      }
      case definition: Defn.Var => {
        val mods = modifiers(definition.mods)
        val patterns = definition.pats.iterator.map(spaced(_).prio(1)).toVector
        val result = definition.decltpe.map(value => L.char(':') + spaced(value))
        val header = mods + L.text("var") + L.intercalate(L.comma, patterns) + result.getOrElse(L.empty)
        header + assignmentBody(definition.body)
      }
      case declaration: (Decl.Val | Decl.Var) => {
        val mods = modifiers(declaration.mods)
        val patterns = declaration.pats.iterator.map(spaced(_)).toVector
        val result = spaced(declaration.decltpe)
        val keyword = declaration match {
          case _: Decl.Val => "val"
          case _: Decl.Var => "var"
        }
        mods + L.text(keyword) + L.intercalate(L.comma, patterns) +
          L.char(':') + result
      }
      case declaration: Decl.Def => {
        val mods = modifiers(declaration.mods)
        val signature = methodSignature(declaration.name, declaration.paramClauseGroups, Some(declaration.decltpe))
        mods + L.text("def") + signature
      }
      case declaration: Decl.Type => {
        val mods = modifiers(declaration.mods)
        val name = spaced(declaration.name)
        val parameters = tree(declaration.tparamClause)
        val bounds = tree(declaration.bounds)
        mods + L.text("type") + name + parameters + bounds
      }
      case declaration: Decl.GivenLike => {
        givenSignature(declaration.mods, declaration.name, declaration.paramClauseGroups, declaration.decltpe)
      }
      case constructor: Ctor.Primary => {
        val mods = L.cat(constructor.mods.iterator.map(spaced(_)).toVector)
        val parameters = constructor.paramClauses.iterator.map(tree(_)).toVector
        mods + (if (mods.isEmpty || parameters.isEmpty) L.empty else L.space) + L.cat(parameters)
      }
      case constructor: Ctor.Secondary => {
        val mods = modifiers(constructor.mods)
        val parameters = constructor.paramClauses.iterator.map(tree(_)).toVector
        val body = assignmentBody(constructor.body)
        mods + L.text("def this") + L.cat(parameters) + body
      }
      case body: Ctor.Block => braces(statements(body, body.init +: body.stats.toVector))
      case init: Init => {
        val tpe = init.tpe match {
          case singleton: Type.Singleton if singleton.ref.isInstanceOf[Term.This] =>
            tree(singleton.ref)
          case tpe => atom(tpe)
        }
        val arguments = init.argClauses.iterator.map(tree(_)).toVector
        tpe + L.cat(arguments)
      }
      case self: Self => {
        val name = tree(self.name)
        val tpe = self.decltpe.map(value => L.char(':') + spaced(value))
        val alias = if (name.isEmpty && tpe.nonEmpty) L.char('_') else name
        alias + tpe.getOrElse(L.empty) + arrowSuffix
      }
      case template: Template => {
        val header = templateHeader(template)
        val body = tree(template.body)
        L.spread(Vector(header, body).filter(_.nonEmpty))
      }
      case body: Template.Body => {
        val self = body.selfOpt.map(tree(_))
        val stats = statements(body, body.stats)
        braces(L.intercalate(hardLine, (self.toVector :+ stats).filter(_.nonEmpty)))
      }
      case block: Stat.Block => braces(statements(block, block.stats))
      case obj: Pkg.Object => {
        val mods = modifiers(obj.mods)
        val name = spaced(obj.name)
        val template = templateSuffix(obj.templ)
        L.text("package ") + mods + L.text("object") + name + template
      }
      case annotation: Mod.Annot => L.char('@') + tree(annotation.init)
      case _: Mod.Sealed => L.text("sealed")
      case _: Mod.Open => L.text("open")
      case _: Mod.Case => L.text("case")
      case _: Mod.Abstract => L.text("abstract")
      case _: Mod.ValParam => L.text("val")
      case _: Mod.VarParam => L.text("var")
      case _: Mod.Infix => L.text("infix")
      case _: Mod.Opaque => L.text("opaque")
      case _: Mod.Erased => L.text("erased")
      case _: Mod.Tracked => L.text("tracked")
      case _: Mod.Into => L.text("into")

      case exported: Export => {
        val docs = exported.importers.iterator.map(spaced(_)).toVector
        L.text("export") + L.intercalate(L.comma, docs)
      }
      case arguments: Pat.ArgClause => clause(arguments, arguments.values, "(", ")")
      case enumerators: Term.EnumeratorsBlock =>
        braces(statements(enumerators, enumerators.enums))
      case generator: Enumerator.Generator => {
        val pattern = tree(generator.pat)
        val rhs = spaced(generator.rhs)
        pattern + L.text(" <-") + rhs
      }
      case generator: Enumerator.CaseGenerator => {
        val pattern = spaced(generator.pat)
        val rhs = spaced(generator.rhs)
        L.text("case") + pattern + L.text(" <-") + rhs
      }
      case binding: Enumerator.Val => {
        val pattern = tree(binding.pat)
        val rhs = assignmentBody(binding.rhs)
        pattern + rhs
      }
      case guard: Enumerator.Guard => {
        val condition = parenthesized(tree(guard.cond, lineStart = true))
        L.text("if ") + condition
      }
      case attempted: Term.TryClause => {
        val body = requiredBlock(attempted.expr)
        val handler = attempted.catchClause.map {
          case value: Term => requiredBlock(value)
          case value => tree(value)
        }
        val finalizer = attempted.finallyp.map(requiredBlock(_))
        L.text("try ") + body + handler.fold(L.empty)(L.text(" catch ") + _) +
          finalizer.fold(L.empty)(L.text(" finally ") + _)
      }
      case cases: Type.CasesBlock => braces(statements(cases, cases.cases))
      case branch: TypeCase => {
        val pattern = tree(branch.pat)
        val body = tree(branch.body)
        casePrefix + pattern + functionArrow + body
      }
      case _: Type.CapturesAny => L.empty
      case captures: Type.CapturesSet => clause(captures, captures.values, "{", "}")
      case comment: Tree.Comment => verbatim(comment.parts.iterator.map(_.value).mkString)
      case comments: Tree.Comments => L.stack(comments.values.iterator.map(tree(_)).toVector)
      case _: Defn.Macro | _: Type.Existential | _: Type.Bounds |
          _: MultiSource | _: scala.meta.internal.trees.Quasi =>
        throw FormatError.Unsupported(value.productPrefix)
      // Tree is open; an unknown dependency node must fail rather than lose source content.
      case unexpected =>
        throw FormatError.Unsupported(s"unexpected Scalameta node: ${unexpected.productPrefix}")
    }

  }
}
