package csf.layout

import cats.Eval
import scala.annotation.tailrec
import scala.collection.mutable

object ImmutablePrettyPrinter {
  enum Layout(val isEmpty: Boolean) {
    case Text(value: String) extends Layout(value.isEmpty)
    case Concat(parts: Vector[Layout]) extends Layout(parts.forall(_.isEmpty))
    case HardLine extends Layout(false)
    case SoftLine(flat: String = " ") extends Layout(false)
    case SharedLineBreak(first: Int, second: Int) extends Layout(false)
    case Group(body: Layout, rollback: Set[Int] = Set.empty) extends Layout(body.isEmpty)
    case Indent(amount: Int, child: Layout, always: Boolean) extends Layout(child.isEmpty)
    case Align(child: Layout) extends Layout(child.isEmpty)
    case Priority(index: Int, child: Layout) extends Layout(child.isEmpty)

    def +(other: Layout): Layout = (this, other) match {
      case (Concat(left), _) if left.isEmpty => other
      case (_, Concat(right)) if right.isEmpty => this
      case (Concat(left), Concat(right)) => Concat(left ++ right)
      case (Concat(left), right) => Concat(left :+ right)
      case (left, Concat(right)) => Concat(left +: right)
      case (left, right) => Concat(Vector(left, right))
    }

    def nonEmpty: Boolean = !isEmpty

    def grouped: Layout = Group(this)
    def aligned: Layout = Align(this)
    def indent(amount: Int): Layout = Indent(amount, this, always = false)
    def hardIndent(amount: Int): Layout = Indent(amount, this, always = true)
    def prio(index: Int): Layout = Priority(index, this)
  }

  object Layout {
    val empty: Layout = Concat(Vector.empty)
    val space: Layout = Text(" ")
    val comma: Layout = Text(",")
    val line: Layout = SoftLine()
    val lineBreak: Layout = SoftLine("")

    def text(value: String): Layout = if (value.isEmpty) empty else Text(value)
    def char(value: Char): Layout = text(value.toString)
    def hardLine: Layout = HardLine
    def lineBreakOn(first: Int, second: Int): Layout =
      if (first == second) lineBreak.prio(first) else SharedLineBreak(first, second)

    def cat(parts: IterableOnce[Layout]): Layout = {
      val layouts = parts.iterator.toVector
      if (layouts.isEmpty) empty
      else if (layouts.size == 1) layouts.head
      else Concat(layouts)
    }

    def intercalate(separator: Layout, parts: IterableOnce[Layout]): Layout = {
      val layouts = parts.iterator
      if (!layouts.hasNext) empty
      else {
        val first = layouts.next()
        cat(Iterator.single(first) ++ layouts.flatMap(part => Iterator(separator, part)))
      }
    }

    def spread(parts: IterableOnce[Layout]): Layout = intercalate(space, parts)
    def stack(parts: IterableOnce[Layout]): Layout = intercalate(hardLine, parts)
  }

  private type Measure = ImmutableLayoutMeasure
  private val Measure = ImmutableLayoutMeasure

  private final case class Rank(byPriority: Boolean, index: Int)
  private final case class Scope(parent: Int, rank: Rank, rollback: Boolean)
  private final case class Tier(scope: Int, rank: Rank, rollback: Boolean, sites: Array[Int], firstAffected: Int)

  private enum LineOpt {
    case Hard
    case Soft(flat: String, tier: Int)
    case Shared(first: Int, second: Int)
  }

  // Node IDs are postorder. Every subtree occupies a contiguous ID interval.
  private enum Tree(val first: Int, val last: Int, val measure: Measure, val remaining: Int) {
    case Token(id: Int, text: String, width: Measure) extends Tree(id, id, width, 0)
    case Line(id: Int, option: LineOpt, broken: Boolean, width: Measure)
        extends Tree(id, id, width, if (broken) 0 else 1)
    case Pair(id: Int, left: Tree, right: Tree)
        extends Tree(left.first, id, left.measure + right.measure, left.remaining + right.remaining)
    case Grp(id: Int, body: Tree) extends Tree(body.first, id, body.measure, body.remaining)
    case Indent(id: Int, amount: Int, active: Boolean, body: Tree)
        extends Tree(body.first, id, body.measure.nested(if (active) amount else 0), body.remaining)
    case Align(id: Int, body: Tree) extends Tree(body.first, id, body.measure.aligned, body.remaining)
  }

  final class Compiled private[ImmutablePrettyPrinter] (
      private[ImmutablePrettyPrinter] val root: Tree,
      private[ImmutablePrettyPrinter] val scopes: Array[Scope],
      private[ImmutablePrettyPrinter] val tiers: Array[Tier],
  )

  final case class Result(text: String, maxColumn: Int, breaks: Int, trials: Int)

  def compile(layout: Layout): Compiled = {
    val scopes = mutable.ArrayBuffer(Scope(-1, Rank(false, 0), false))
    val tiers = mutable.ArrayBuffer.empty[Tier]
    val sites = mutable.ArrayBuffer.empty[mutable.ArrayBuffer[Int]]
    val firstAffected = mutable.ArrayBuffer.empty[Int]
    var nextId = 0

    def id(): Int = {
      val value = nextId
      nextId += 1
      value
    }

    def allocate(scope: Int, rank: Rank, rollback: Boolean): Int = {
      val index = tiers.size
      tiers += Tier(scope, rank, rollback, Array.emptyIntArray, Int.MaxValue)
      sites += mutable.ArrayBuffer.empty[Int]
      firstAffected += Int.MaxValue
      index
    }

    def recordSite(tier: Int, node: Int, affected: Int): Unit = {
      sites(tier) += node
      firstAffected(tier) = firstAffected(tier).min(affected)
    }

    def token(text: String): Tree = Tree.Token(id(), text, Measure.text(text))

    def sequence(size: Int)(element: Int => Eval[Tree]): Eval[Tree] = {
      def build(from: Int, until: Int): Eval[Tree] = until - from match {
        case 0 => Eval.now(token(""))
        case 1 => Eval.defer(element(from))
        case count =>
          val middle = from + count / 2
          build(from, middle).flatMap { left =>
            build(middle, until).map(right => Tree.Pair(id(), left, right))
          }
      }
      build(0, size)
    }

    def lowerGroup(body: Layout, scope: Int, rollback: Set[Int]): Eval[Tree] = {
      lazy val tiersByPriority = mutable.Map.empty[Int, Int]
      var position = 0

      def nextRank(): Rank = {
        val rank = Rank(false, position)
        position += 1
        rank
      }

      def tier(index: Int): Int =
        tiersByPriority.getOrElseUpdate(index, allocate(scope, Rank(true, index), rollback(index)))

      def lower(value: Layout, priority: Option[Int]): Eval[Tree] = value match {
        case Layout.Priority(index, child) => Eval.defer(lower(child, Some(index)))
        case Layout.Concat(parts) => sequence(parts.size)(i => lower(parts(i), priority))
        case Layout.Text(text) => Eval.now(token(text))
        case Layout.HardLine => Eval.now(Tree.Line(id(), LineOpt.Hard, true, Measure.line))
        case Layout.SoftLine(flat) =>
          require(!flat.contains('\n'), "A flat soft line must be single-line")
          val key = tier(priority.getOrElse(0))
          val nodeId = id()
          recordSite(key, nodeId, nodeId)
          Eval.now(Tree.Line(nodeId, LineOpt.Soft(flat, key), false, Measure.text(flat)))
        case Layout.SharedLineBreak(first, second) =>
          val firstTier = tier(first)
          val secondTier = tier(second)
          val nodeId = id()
          recordSite(firstTier, nodeId, nodeId)
          recordSite(secondTier, nodeId, nodeId)
          Eval.now(Tree.Line(nodeId, LineOpt.Shared(firstTier, secondTier), false, Measure.text("")))
        case Layout.Indent(amount, child, always) =>
          require(amount >= 0, "Indentation must be nonnegative")
          Eval.defer(lower(child, None)).map { inner =>
            val nodeId = id()
            if (!always) recordSite(tier(priority.getOrElse(0)), nodeId, inner.first)
            Tree.Indent(nodeId, amount, always, inner)
          }
        case Layout.Align(child) =>
          Eval.defer(lower(child, None)).map(inner => Tree.Align(id(), inner))
        case Layout.Group(child, childRollback) =>
          val group = scopes.size
          val rank = priority.fold(nextRank())(index => Rank(true, index))
          scopes += Scope(scope, rank, priority.exists(rollback))
          Eval.defer(lowerGroup(child, group, childRollback)).map(inner => Tree.Grp(id(), inner))
      }

      lower(body, None)
    }

    val root = lowerGroup(layout, 0, Set.empty).value
    val indexed = tiers.iterator.zipWithIndex.map { case (tier, index) =>
      tier.copy(sites = sites(index).toArray, firstAffected = firstAffected(index))
    }.toArray
    new Compiled(root, scopes.toArray, indexed)
  }

  private def breakTier(root: Tree, sites: Array[Int]): Tree = {
    def update(node: Tree, from: Int, until: Int): Eval[Tree] =
      if (from == until) Eval.now(node)
      else node match {
        case Tree.Pair(id, left, right) =>
          var low = from
          var high = until
          while (low < high) {
            val middle = low + (high - low) / 2
            if (sites(middle) < right.first) low = middle + 1
            else high = middle
          }
          val split = low
          if (split == from) Eval.defer(update(right, split, until)).map(Tree.Pair(id, left, _))
          else if (split == until) Eval.defer(update(left, from, split)).map(Tree.Pair(id, _, right))
          else Eval.defer(update(left, from, split)).flatMap { updatedLeft =>
            update(right, split, until).map(Tree.Pair(id, updatedLeft, _))
          }
        case Tree.Grp(id, body) => Eval.defer(update(body, from, until)).map(Tree.Grp(id, _))
        case Tree.Indent(id, amount, active, body) =>
          val activates = sites(until - 1) == id
          val end = if (activates) until - 1 else until
          Eval.defer(update(body, from, end)).map(Tree.Indent(id, amount, active || activates, _))
        case Tree.Align(id, body) => Eval.defer(update(body, from, until)).map(Tree.Align(id, _))
        case Tree.Line(id, option, _, _) => Eval.now(Tree.Line(id, option, true, Measure.line))
        case _: Tree.Token => throw new IllegalStateException("A text token is not a tier site")
      }
    update(root, 0, sites.length).value
  }

  private final case class Cursor(column: Int, line: Int, occupied: Boolean) {
    def advance(measure: Measure, indent: Int): Cursor =
      Cursor(measure.endColumn(column, indent), line + measure.lines, measure.endOccupied(occupied))
  }

  private val start = Cursor(0, 0, false)

  private def lineAt(root: Tree, id: Int): Int = {
    @tailrec
    def loop(node: Tree, line: Int): Int = node match {
      case Tree.Pair(_, left, right) =>
        if (id < right.first) loop(left, line)
        else loop(right, line + left.measure.lines)
      case Tree.Grp(_, body) => loop(body, line)
      case Tree.Indent(_, _, _, body) => loop(body, line)
      case Tree.Align(_, body) => loop(body, line)
      case _ => line
    }
    loop(root, 0)
  }

  private def overflowingLine(root: Tree, width: Int, fromLine: Int): Int = {
    def search(node: Tree, cursor: Cursor, indent: Int): Eval[Int] =
      if (cursor.line + node.measure.lines < fromLine ||
          node.measure.maxColumn(cursor.column, indent, cursor.occupied) <= width) Eval.now(-1)
      else node match {
        case Tree.Pair(_, left, right) =>
          Eval.defer(search(left, cursor, indent)).flatMap {
            case -1 => search(right, cursor.advance(left.measure, indent), indent)
            case found => Eval.now(found)
          }
        case Tree.Grp(_, body) => Eval.defer(search(body, cursor, indent))
        case Tree.Indent(_, amount, active, body) =>
          Eval.defer(search(body, cursor, indent + (if (active) amount else 0)))
        case Tree.Align(_, body) => Eval.defer(search(body, cursor, cursor.column))
        case _: Tree.Token if node.measure.lines != 0 =>
          // Interior lines of atomic text have neither external columns nor break sites.
          val first = node.measure.firstWidth
          if (cursor.line >= fromLine && (cursor.occupied || first != 0) && cursor.column + first > width)
            Eval.now(cursor.line)
          else if (node.measure.lastColumn > width) Eval.now(cursor.line + node.measure.lines)
          else Eval.now(-1)
        case _ => Eval.now(if (cursor.line >= fromLine) cursor.line else -1)
      }
    search(root, start, 0).value
  }

  private final case class Point(id: Int, offset: Int)
  private val begin = Point(-1, 0)
  private val end = Point(Int.MaxValue, 0)

  @tailrec
  private def newlineAt(node: Tree, index: Int): Point = node match {
    case Tree.Pair(_, left, right) =>
      if (index < left.measure.lines) newlineAt(left, index)
      else newlineAt(right, index - left.measure.lines)
    case Tree.Grp(_, body) => newlineAt(body, index)
    case Tree.Indent(_, _, _, body) => newlineAt(body, index)
    case Tree.Align(_, body) => newlineAt(body, index)
    case Tree.Line(id, _, _, _) => Point(id, 0)
    case Tree.Token(id, text, _) =>
      if (index == node.measure.lines - 1) Point(id, text.lastIndexOf('\n'))
      else {
        var offset = text.indexOf('\n')
        var remaining = index
        while (remaining > 0) {
          offset = text.indexOf('\n', offset + 1)
          remaining -= 1
        }
        Point(id, offset)
      }
  }

  private final case class Window(from: Point, until: Point) {
    def overlaps(node: Tree): Boolean = node.last >= from.id && node.first <= until.id
    def contains(node: Tree): Boolean = from.id < node.first && node.last < until.id
    def startAt(id: Int): Int = if (id == from.id) from.offset else 0
    def endAt(id: Int, length: Int): Int = if (id == until.id) until.offset else length

    def maxColumn(root: Tree): Int = {
      def loop(node: Tree, cursor: Cursor, indent: Int): Eval[Int] =
        if (!overlaps(node)) Eval.now(0)
        else if (contains(node)) Eval.now(node.measure.maxColumn(cursor.column, indent, cursor.occupied))
        else node match {
          case Tree.Pair(_, left, right) =>
            // Even a clipped prefix can set the anchor of an Align in the window.
            Eval.defer(loop(left, cursor, indent)).flatMap { a =>
              loop(right, cursor.advance(left.measure, indent), indent).map(a.max(_))
            }
          case Tree.Grp(_, body) => Eval.defer(loop(body, cursor, indent))
          case Tree.Indent(_, amount, active, body) =>
            Eval.defer(loop(body, cursor, indent + (if (active) amount else 0)))
          case Tree.Align(_, body) => Eval.defer(loop(body, cursor, cursor.column))
          case Tree.Token(id, text, _) =>
            val offset = startAt(id)
            val measure = Measure.text(text.substring(offset, endAt(id, text.length)))
            val tokenStart = if (offset == 0) cursor else start
            Eval.now(measure.maxColumn(tokenStart.column, indent, tokenStart.occupied))
          case Tree.Line(id, _, _, width) =>
            // A window edge can bisect a text token or exclude an existing newline.
            Eval.now(if (startAt(id) == 0 && endAt(id, 1) != 0)
              width.maxColumn(cursor.column, indent, cursor.occupied) else 0)
        }
      loop(root, start, 0).value
    }
  }

  private enum Candidate {
    case Break(tier: Int)
    case Descend(scope: Int)
  }

  private final case class Trial(tree: Tree, firstAffected: Int)

  private def candidates(root: Tree, focus: Window, width: Int): mutable.LinkedHashSet[Int] = {
    val fitting = mutable.LinkedHashSet.empty[Int]
    val beyondWidth = mutable.LinkedHashSet.empty[Int]

    def record(tier: Int, cursor: Cursor): Unit = {
      if (!cursor.occupied || cursor.column <= width) fitting += tier
      else if (fitting.isEmpty) beyondWidth += tier
    }

    def collect(node: Tree, cursor: Cursor, indent: Int): Eval[Unit] =
      if (node.remaining == 0 || !focus.overlaps(node)) Eval.Unit
      else node match {
        case Tree.Pair(_, left, right) =>
          Eval.defer(collect(left, cursor, indent)).flatMap { _ =>
            collect(right, cursor.advance(left.measure, indent), indent)
          }
        case Tree.Grp(_, body) => Eval.defer(collect(body, cursor, indent))
        case Tree.Indent(_, amount, active, body) =>
          Eval.defer(collect(body, cursor, indent + (if (active) amount else 0)))
        case Tree.Align(_, body) => Eval.defer(collect(body, cursor, cursor.column))
        case Tree.Line(_, LineOpt.Soft(_, tier), false, _) =>
          record(tier, cursor)
          Eval.Unit
        case Tree.Line(_, LineOpt.Shared(first, second), false, _) =>
          record(first, cursor)
          record(second, cursor)
          Eval.Unit
        case _ => Eval.Unit
      }

    collect(root, start, 0).value
    if (fitting.isEmpty) beyondWidth else fitting
  }

  private def byScope(compiled: Compiled, keys: Iterable[Int]): mutable.Map[Int, mutable.ArrayBuffer[Candidate]] = {
    val grouped = mutable.HashMap.empty[Int, mutable.ArrayBuffer[Candidate]]
    keys.foreach { key =>
      var scope = compiled.tiers(key).scope
      var entry: Candidate = Candidate.Break(key)
      while (scope >= 0) {
        grouped.get(scope) match {
          case Some(entries) =>
            entries += entry
            scope = -1
          case None =>
            grouped(scope) = mutable.ArrayBuffer(entry)
            entry = Candidate.Descend(scope)
            scope = compiled.scopes(scope).parent
        }
      }
    }
    grouped
  }

  def solve(compiled: Compiled, width: Int): Result = {
    require(width >= 0, "Width must be nonnegative")
    var root = compiled.root
    var fromLine = 0
    var breaks = 0
    var trials = 0

    def repair(focus: Window): Option[Trial] = {
      def attempt(key: Int): Trial = {
        trials += 1
        val tier = compiled.tiers(key)
        Trial(breakTier(root, tier.sites), tier.firstAffected)
      }

      val keys = candidates(root, focus, width)
      if (keys.isEmpty) return None
      // With only one tier, every deferral falls back to this same trial.
      if (keys.size == 1) return Some(attempt(keys.head))
      val eligible = byScope(compiled, keys)

      def rank(candidate: Candidate): Rank = candidate match {
        case Candidate.Break(tier) => compiled.tiers(tier).rank
        case Candidate.Descend(scope) => compiled.scopes(scope).rank
      }

      def clears(trial: Tree): Boolean = focus.maxColumn(trial) <= width

      def propose(candidate: Candidate): Eval[Option[Trial]] = candidate match {
        case Candidate.Break(tier) => Eval.later(Some(attempt(tier)))
        case Candidate.Descend(scope) => choose(scope)
      }

      def mayDefer(candidate: Candidate): Boolean = candidate match {
        case Candidate.Break(tier) => compiled.tiers(tier).rollback
        case Candidate.Descend(scope) => compiled.scopes(scope).rollback
      }

      def choose(scope: Int): Eval[Option[Trial]] = Eval.defer {
        eligible.get(scope) match {
          case None => Eval.now(None)
          case Some(entries) if entries.size == 1 => propose(entries.head)
          case Some(entries) =>
            val ordered = entries.sortBy { entry =>
              val value = rank(entry)
              (if (value.byPriority) 0 else 1, -value.index.toLong)
            }
            def next(i: Int, deferred: Option[Trial]): Eval[Option[Trial]] =
              if (i == ordered.size) Eval.now(deferred)
              else {
                val candidate = ordered(i)
                propose(candidate).flatMap {
                  case trial @ Some(result) if !mayDefer(candidate) || clears(result.tree) => Eval.now(trial)
                  case trial => next(i + 1, deferred.orElse(trial))
                }
              }
            next(0, None)
        }
      }

      choose(0).value
    }

    var searching = root.remaining != 0
    while (searching) {
      val line = overflowingLine(root, width, fromLine)
      if (line < 0) searching = false
      else {
        val from = if (line == 0) begin else {
          val previous = newlineAt(root, line - 1)
          previous.copy(offset = previous.offset + 1)
        }
        val until = if (line == root.measure.lines) end else newlineAt(root, line)
        repair(Window(from, until)) match {
          case Some(trial) =>
            // Every earlier line was already checked and is unchanged by this tier.
            fromLine = lineAt(root, trial.firstAffected)
            root = trial.tree
            breaks += 1
            searching = root.remaining != 0
          case None => fromLine = line + 1
        }
      }
    }

    Result(write(root), root.measure.maxColumn(0, 0, false), breaks, trials)
  }

  def render(compiled: Compiled, width: Int): String = solve(compiled, width).text

  private val spaces = " " * 64

  private def write(root: Tree): String = {
    val output = new java.lang.StringBuilder
    var pending = 0
    var column = 0

    def append(text: String): Unit = {
      if (text.nonEmpty) {
        if (pending != 0 && text.charAt(0) != '\n') {
          if (pending <= spaces.length) output.append(spaces, 0, pending)
          else output.append(" " * pending)
        }
        output.append(text)
        pending = 0
      }
    }

    def emit(node: Tree, indent: Int): Eval[Unit] = node match {
      case Tree.Token(_, text, width) =>
        append(text)
        column = width.endColumn(column, 0)
        Eval.Unit
      case Tree.Line(_, _, true, _) =>
        output.append('\n')
        pending = indent
        column = indent
        Eval.Unit
      case Tree.Line(_, LineOpt.Soft(flat, _), false, _) =>
        append(flat)
        column += flat.length
        Eval.Unit
      case Tree.Line(_, _: LineOpt.Shared, false, _) => Eval.Unit
      case Tree.Line(_, LineOpt.Hard, false, _) => throw new IllegalStateException("Unbroken hard line")
      case Tree.Pair(_, left, right) => Eval.defer(emit(left, indent)).flatMap(_ => emit(right, indent))
      case Tree.Grp(_, body) => Eval.defer(emit(body, indent))
      case Tree.Indent(_, amount, active, body) =>
        Eval.defer(emit(body, indent + (if (active) amount else 0)))
      case Tree.Align(_, body) => Eval.defer(emit(body, column))
    }

    emit(root, 0).value
    output.toString
  }
}
