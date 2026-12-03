/*
 * Copyright (c) 2023-2026 Sebastian I. Gliţa-Catina <gseba@users.sourceforge.net>
 *
 * Permission is hereby granted, free of charge, to any person obtaining
 * a copy of this software and associated documentation files (the
 * "Software"), to deal in the Software without restriction, including
 * without limitation the rights to use, copy, modify, merge, publish,
 * distribute, sublicense, and/or sell copies of the Software, and to
 * permit persons to whom the Software is furnished to do so, subject to
 * the following conditions:
 *
 * The above copyright notice and this permission notice shall be
 * included in all copies or substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
 * EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
 * MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT.
 * IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY
 * CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT,
 * TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE
 * SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
 *
 * [Except as contained in this notice, the name of Sebastian I. Gliţa-Catina
 * shall not be used in advertising or otherwise to promote the sale, use
 * or other dealings in this Software without prior written authorization
 * from Sebastian I. Gliţa-Catina.]
 */

package basc
package parser

import emitter.shared.Meta.rateʹ

import BioAmbients.*
import Calculus.*
import Encoding.*
import scala.util.parsing.combinator.basc.parser.Expansion.Duplications


abstract class Calculus extends BioAmbients:

  def equation(using Duplications): Parser[Bindʹ] =
    positioned(invocation(true)) >> {
      case bind: `(*)` if _settings.exclude =>
        ".*".r ^^ { _ => (bind, false, ∅()) }
      case bind: `(*)` =>
        val bound = bind.free
        _code = -1
        _directive = None
        given Bindings = Bindings() ++ bound.map(_ -> Occurrence(None, pos()))
        given Int = 1
        "="~> positioned(choice) ^^ { _sum =>
          val sum = _sum.flatten
          val free = _sum.free ++ sum.capitals
          if (free &~ bound).nonEmpty
          then
            throw EquationFreeNamesException(bind.identifier, free &~ bound)
          (bind, _settings.traces.isDefined, sum)
        }
    }

  def choice(using Bindings, Duplications, Int): Parser[+] =
    scale >> { scaling =>
      val scalingʹ = scaling.abs
      given Int = if scalingʹ == 1 then summon[Int] else scalingʹ
      rep1sep(positioned(parallel), "+") ^^ { it =>
        val ns = it.map(_.free)
        if scalingʹ == 0
        then
          ∅()
        else if scalingʹ == 1
        then
          `+`(it*).free = ns.reduce(_ ++ _)
        else
          `+`((1 to scalingʹ).flatMap(_ => it.map(_.deepcopy(sπ_id, sζ_id)))*).free = ns.reduce(_ ++ _)
      }
    }

  def choiceʹ(using Bindings, Duplications, Int): Parser[+] =
    opt( "("~>positioned(choice)<~")" ) ^^ (_.getOrElse(∅()))

  def parallel(using Bindings, Duplications, Int): Parser[∥] =
    scale >> { scaling =>
      val scalingʹ = scaling.abs
      given Int = if scalingʹ == 1 then summon[Int] else scalingʹ
      rep1sep(positioned(sequential), "|") ^^ { it =>
        val ns = it.map(_.free)
        if scalingʹ == 0
        then
          val pos = it.head.pos
          ∥(`.`(∅(pos)).setPos(pos))
        else if scalingʹ == 1
        then
          ∥(it*).free = ns.reduce(_ ++ _)
        else
          ∥((1 to scalingʹ).flatMap(_ => it.map(_.deepcopy(sπ_id, sζ_id)))*).free = ns.reduce(_ ++ _)
      }
  }

  def sequential(using bindings: Bindings)(using Duplications, Int): Parser[`.`] =
    given Bindings = Bindings(bindings)
    prefixes ~ ( positioned(leaf) | positioned(choiceʹ) ) ^^ {
      case (it, (bound, free)) ~ (end: (+ | -)) =>
        bindings ++= cleaned
        `.`(end, it*).free = free ++ (end.free &~ bound)
    }

  def prefixes(using Bindings, Int): Parser[(List[Pre], (Names, Names))] =
    rep(positioned(prefix)) ^^ { it =>
      val (bs, names) = it.map(_.bound) -> it.map(_.free)
      val free = Names()
      names
        .zipWithIndex
        .foreach { (ns, i) =>
          val bound = bs
            .take(i)
            .reduceOption(_ ++ _)
            .getOrElse(Names())
          free ++= ns -- bound
        }
      val bound = bs.reduceOption(_ ++ _).getOrElse(Names())
      it -> (bound, free)
    }

  def prefix(using Bindings, Int): Parser[Pre] =
    "ν"~>"("~>names<~")" ^^ { // restriction
      case it if !it.forall(_._1.isSymbol) =>
        throw PrefixChannelsParsingException(it.filterNot(_._1.isSymbol).map(_._1)*)
      case it => it.unzip match
        case (λs, bs) =>
          val bound = bs.reduce(_ ++ _)
          BindingOccurrence(bound)
          ν(λs.map(_.asSymbol.name)*).bound = bound
    } |
    μ<~"." ^^ { it =>
      PendingOccurrence(it.free)
      BindingOccurrence(it.bound)
      it
    } |
    ζ<~"." ^^ { it =>
      PendingOccurrence(it.free)
      it
    }

  def leaf(using Bindings, Duplications, Int): Parser[AST] =
    "["~condition~"]"~positioned(choice) ^^ { // (mis)match
      case _ ~ cond ~ _ ~ t =>
        ?:(cond._1, t, None).free = cond._2 ++ t.free
    } |
    "if"~condition~"then"~positioned(choice)~"else"~positioned(choice) ^^ { // if then else
      case _ ~ cond ~ _ ~ t ~ _ ~ f =>
        ?:(cond._1, t, Some(f)).free = (cond._2 ++ (t.free ++ f.free))
    } |
    condition~"?"~positioned(choice)~":"~positioned(choice) ^^ { // Elvis operator
      case cond ~ _ ~ t ~ _ ~ f =>
        ?:(cond._1, t, Some(f)).free = (cond._2 ++ (t.free ++ f.free))
    } |
    ("!"|"¡") ~ scale >> { // [guarded] replication
      case lin ~ parallelism =>
        var parallelismʹ = if parallelism == -1 then _settings.replication._1 else parallelism
        if parallelismʹ.abs == 1 && (_settings.replication._2 || lin == "¡" ) && emitter.featuresLinearReplication then parallelismʹ = Int.MinValue
        parallelismʹ = if parallelismʹ < 2 || !(_settings.replication._2 || lin == "¡" ) || !emitter.featuresLinearReplication then parallelismʹ else -parallelismʹ
        opt( pace ) ~ opt( "."~>(positioned(μ) | positioned(ζ))<~"." ) >> { // [guarded] replication
          case _ ~ Some(π(_, λ(ch: Symbol), _, Some(cons), _, _)) if cons.nonEmpty && cons != "ν" =>
            throw ConsGuardParsingException(cons, ch.name)
          case pace ~ Some(π @ π(_, λ(ch: Symbol), λ(par: Symbol), Some(cons), _, _)) =>
            if ch == par
            then
              if emitter.hasReplicationInputGuardFlaw(parallelismʹ)
              then
                warn(throw GuardParsingException(ch.name, cons.isEmpty))
            val (bound, free) = π.bound -> π.free
            PendingOccurrence(free)
            BindingOccurrence(bound)
            positioned(choice) ^^ { sum =>
              val πʹ = π.cc()('!' + π.υidυ)
              `!`(parallelismʹ, pace, Some(πʹ), sum).free = free ++ (sum.free &~ bound)
            }
          case pace ~ Some(μ) =>
            val free = μ.free
            PendingOccurrence(free)
            positioned(choice) ^^ { sum =>
              val μʹ: μ | ζ = {
                μ match
                  case it: π =>
                    it.cc()('!' + it.υidυ)
                  case it: τ =>
                    it.cc()('!' + it.υidυ)
                  case it: ζ =>
                    it.cc()('!' + it.υidυ)
              }
              `!`(parallelismʹ, pace, Some(μʹ), sum).free = free ++ sum.free
            }
          case pace ~ _ =>
            positioned(choice) ^^ { sum =>
              `!`(parallelismʹ, pace, None, sum).free = sum.free
            }
        }
    } |
    positioned {
      opt(stringLiteral) ~ ("["~>positioned(choice)<~"]") ^^ { // ambient
        case Some(label) ~ _ if label.contains(',') =>
          throw AmbientLabelParsingException(label)
        case label ~ sum =>
          val labelʹ = label.map(_.stripPrefix("\"").stripSuffix("\""))
          `[]`(labelʹ, sum).free = sum.free
      }
    } |
    positioned(capital) ^^ { it =>
      PendingOccurrence(it.free)
      it
    } |
    positioned(invocation()) ^^ { it =>
      PendingOccurrence(it.free)
      it
    } |
    positioned(instantiation)

  def capital: Parser[`{}`]

  def instantiation(using Bindings, Duplications, Int): Parser[`⟦⟧`]

  def condition(using Bindings): Parser[(((λ, λ), Boolean), Names)] = "("~>condition<~")" |
    name~("="|"≠")~name ^^ {
      case (lhs, free_lhs) ~ mismatch ~ (rhs, free_rhs) =>
        val free = free_lhs ++ free_rhs
        PendingOccurrence(free)
        (lhs -> rhs -> (mismatch != "=")) -> free
    }

  def invocation(equation: Boolean = false): Parser[`(*)`] =
    IDENT ~ opt( "("~> names ~ opt(if equation then "*" else "") <~")" ) ^^ {
      case identifier ~ Some(params ~ _) if equation && !params.forall(_._1.isSymbol) =>
        throw EquationParamsException(identifier, params.filterNot(_._1.isSymbol).map(_._1)*)
      case "Self" ~ Some(params ~ init) =>
        val paramsʹ = if equation && init.isDefined
                      then params.map(_._1).init
                      else params.map(_._1)
        self += _code
        `(*)`("Self_" + _code, paramsʹ*).free = params.map(_._2).reduce(_ ++ _)
      case "Self" ~ _ =>
        self += _code
        `(*)`("Self_" + _code)
      case identifier ~ Some(params ~ init) =>
        val paramsʹ = if equation && init.isDefined
                      then params.map(_._1).init
                      else params.map(_._1)
        identifier match
          case s"Self_$n" if (try { n.toInt; true } catch _ => false) =>
            self += n.toInt
          case _ =>
        `(*)`(identifier, paramsʹ*).free = params.map(_._2).reduce(_ ++ _)
      case identifier ~ _ =>
        identifier match
          case s"Self_$n" if (try { n.toInt; true } catch _ => false) =>
            self += n.toInt
          case _ =>
        `(*)`(identifier)
    }

  /**
   * Agent identifiers start with upper case.
   * @return
   */
  def IDENT: Parser[String] =
      "" ~> // handle whitespace
      rep1(acceptIf(Character.isUpperCase)("agent identifier expected but '" + _ + "' found"),
          elem("agent identifier part", { (ch: Char) => Character.isJavaIdentifierPart(ch) || ch == '\'' || ch == '"' })) ^^ (_.mkString)


object Calculus:

  export ast.{ AST, Bindʹ, Bind, Cast, λ, -, μ, Pre }
  export Pre.*, AST.*


  // exceptions

  import Expression.ParsingException

  abstract class EquationParsingException(msg: String, cause: Throwable = null)
      extends ParsingException(msg, cause)

  case class EquationParamsException(identifier: String, params: λ*)
      extends EquationParsingException(s"""The "formal" parameters (${params.mkString(", ")}) are not names in the left hand side of $identifier""")

  case class EquationFreeNamesException(identifier: String, free: Names)
      extends EquationParsingException(s"""The free names (${free.map(_.name).mkString(", ")}) in the right hand side are not formal parameters of the left hand side of $identifier""")

  case class PrefixChannelsParsingException(names: λ*)
      extends PrefixParsingException(s"""${names.mkString(", ")} are not channel names but ${names.map(_.kind).mkString(", ")}""")

  case class GuardParsingException(name: String, input: Boolean)
      extends PrefixParsingException(s"""$name is both the channel name and ${if input then "the binding parameter name in an input guard" else "the new name in a bound output guard"}""")

  case class ConsGuardParsingException(cons: String, name: String)
      extends PrefixParsingException(s"A name $name that knows how to CONS (`$cons') is used as replication guard")

  case class AmbientLabelParsingException(label: String)
      extends ParsingException(s"An ambient label $label contains commas")


  // functions

  extension (self: String)

    def id(it: μ | ζ, ch: String, p: String, r: Any, dc: String)(using agent: String): String =
      val (line, col) = it.location
      val l = s"$self@$line.$col"
      it.υidυ + "," + ch + "," + p + "," + l + "," + rateʹ(r) + "," + agent + "," + dc

    def relabelled(using String): Seq[Pre] => Seq[Pre] =
      _.map {
        case it: τ =>
          it.cc()(id(it, "τ", "", it.rate.get, "local"))
        case it @ π(dir, λ(Symbol(name)), _, None | Some("" | "ν"), rate, _) =>
          val polarity = it.polarity match { case Some("") => true case _ => false }
          it.cc()(id(it, name, polarity.toString, rate.get, dir.toString))
        case it @ ζ(cap, name, polarity, rate, _) =>
          it.cc()(id(it, name, polarity.toString, rate.get, cap.toString))
        case it => it
      }

    inline def relabelledʹ(it: Some[μ | ζ])(using String): Option[μ | ζ] =
      relabelled(it.toSeq).headOption.asInstanceOf[Option[μ | ζ]]


  extension [T <: AST](ast: T)

    def deepcopy(sπ_id: => String, sζ_id: => String): T =

      inline given Conversion[AST, T] = _.asInstanceOf[T]

      ast.map {

        case it @ `.`(_, ps*) =>
          val psʹ: Seq[Pre] = ps.map {
            case τ: τ =>
              τ.cc()(sπ_id)
            case π: π =>
              π.cc()(sπ_id)
            case ζ: ζ =>
              ζ.cc()(sζ_id)
            case it => it
          }
          it.cc(prefixes = psʹ)

        case it @ !(_, _, Some(τ: τ), _) =>
          it.cc(guard = Some(τ.cc()('!' + sπ_id)))

        case it @ !(_, _, Some(π: π), _) =>
          it.cc(guard = Some(π.cc()('!' + sπ_id)))

        case it @ !(_, _, Some(ζ: ζ), _) =>
          it.cc(guard = Some(ζ.cc()('!' + sζ_id)))

        case it => it

      }

    def flatten: T =

      inline given Conversion[AST, T] = _.asInstanceOf[T]

      given (Int => (Int, Int)) = ast.lc

      ast match

        case ∅() =>
          ∅(ast.pos)

        case it @ +(∥(`.`(sum: +)), choices*) =>
          val lhs = sum.flatten
          val rhs = `+`(choices*).flatten
          it.cc(choices = lhs.choices.filterNot(`+`(_).isVoid) ++ rhs.choices) match
            case ∅() => ∅(ast.pos)
            case itʹ => itʹ

        case it @ +(par, choices*) =>
          val lhs = `+`(par.flatten)
          val rhs = `+`(choices*).flatten
          it.cc(choices = lhs.choices.filterNot(`+`(_).isVoid) ++ rhs.choices) match
            case ∅() => ∅(ast.pos)
            case itʹ => itʹ

        case it @ ∥(`.`(+(par)), components*) =>
          val lhs = par.flatten
          val rhs = ∥(components*).flatten
          it.cc(components = lhs.components.filterNot(_.isVoid) ++ rhs.components)

        case it @ ∥(seq, components*) =>
          val lhs: ∥ = ∥(seq.flatten)
          val rhs = ∥(components*).flatten
          it.cc(components = lhs.components.filterNot(_.isVoid) ++ rhs.components)

        case it @ `.`(+(∥(`.`(end, psr*))), psl*) =>
          val itʹ = it.cc(end = end, prefixes = psl ++ psr).flatten
          if itʹ.isVoid
          then
            `.`(∅(ast.pos)).setPos(ast.pos)
          else
            itʹ

        case it @ `.`(end, _*) =>
          val itʹ = it.cc(end = end.flatten)
          if itʹ.isVoid
          then
            `.`(∅(ast.pos)).setPos(ast.pos)
          else
            itʹ

        case it @ ?:(_, t, f) =>
          val itʹ = it.cc(t = t.flatten, f = f.map(_.flatten))
          if itʹ.isVoid
          then
            ∅(ast.pos)
          else
            itʹ

        case it @ !(-1, None, None, sum) =>
          val itʹ = sum.flatten match
            case +(∥(`.`(end: !))) => end
            case sumʹ => it.cc(sum = sumʹ)
          if itʹ.isVoid
          then
            ∅(ast.pos)
          else
            itʹ

        case it @ !(_, _, _, sum) =>
          val itʹ = it.cc(sum = sum.flatten)
          if itʹ.isVoid
          then
            ∅(ast.pos)
          else
            itʹ

        case it @ `[]`(_, sum) =>
          val itʹ = it.cc(sum = sum.flatten)
          if itʹ.isVoid
          then
            ∅(ast.pos)
          else
            itʹ

        case it @ `⟦⟧`(definition @ Definition(_, _, _, variables, _), sum, _, pointers)
            if variables.size > pointers.size =>
          val names = variables.drop(pointers.size)
          val (pos, free) = (sum.pos, sum.free -- names)
          val νʹ: ν = ν(names.map(_.name).toSeq*).setPos(pos).bound = names
          val seq = `.`(sum, νʹ).setPos(pos).free = free
          val par = ∥(seq).setPos(pos).free = free
          val sumʹ = `+`(par).setPos(pos).free = free
          val itʹ = it.cc(definition = definition.copy(variables = variables.take(pointers.size)), sum = sumʹ)
          if itʹ.isVoid
          then
            ∅(ast.pos)
          else
            itʹ

        case it: `⟦⟧` if it.isVoid =>
          ∅(ast.pos)

        case _ => ast

    def labelʹ(using String): T =

      inline given Conversion[AST, T] = _.asInstanceOf[T]

      ast match

        case sum @ +(par @ ∥(seq @ `.`(rep @ !(_, _, guard @ Some(_), _sum), it*))) if !it.exists { case Act(it) => it } =>
          sum.cc(choices = Seq(par.cc(components = Seq(seq.cc(end = rep.cc(guard = "+0/0".relabelledʹ(guard), sum = _sum.label("+0/0")))))))

        case _ =>
          ast.label("")

    def label(l: String)(using String): T =

      inline given Conversion[AST, T] = _.asInstanceOf[T]

      object Sum:
        inline implicit def lʹ(i: Int)(using n: Int): String = l + '+' + i + '/' + n

      object Par:
        inline implicit def lʹ(i: Int)(using n: Int): String = l + '∥' + i + '/' + n

      ast match

        case ∅() => ast

        case sum @ +(par @ ∥(it: `.`)) if !it.prefixes.exists { case Act(it) => it } =>
          sum.cc(choices = Seq(par.cc(components = Seq(it.label(l)))))

        case sum @ +(it) =>
          sum.cc(choices = Seq(it.label(l)))

        case sum @ +(it*) =>
          import Sum.*
          given Int = it.size
          sum.cc(choices = it.zipWithIndex.map(_.label(_)))

        case par @ ∥(it*) =>
          import Par.*
          given Int = it.size
          par.cc(components = it.zipWithIndex.map(_.label(_)))

        case seq @ `.`(end, it*) =>
          seq.cc(end = end.label(l), prefixes = l.relabelled(it))

        case it @ ?:(_, t, Some(f)) =>
          import Sum.*
          given Int = 1
          it.cc(t = t.label(0), f = Some(f.label(1)))

        case it @ ?:(_, t, _) =>
          it.cc(t = t.label(l))

        case it @ !(_, _, guard @ Some(_), sum) =>
          val lʹ = l + "+0/0"
          it.cc(guard = lʹ.relabelledʹ(guard), sum = sum.label(lʹ))

        case it @ `[]`(_, sum) =>
          it.cc(sum = sum.label(l))

        case it @ `⟦⟧`(_, sum, _, _) =>
          it.cc(sum = sum.label(l))

        case _ => ast
