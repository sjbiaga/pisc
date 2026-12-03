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
package emitter
package fs2

import scala.meta.*
import dialects.Scala3

import parser.Calculus.*
import parser.Encoding.*
import fs2.Meta.*


object Program:

  given (Int => (Int, Int)) = { _ => (0, 0) }

  private def pace(args: List[Term])(using pace: Option[(Long, String)]) =
    pace match
      case Some((time, unit)) => Term.Select(Lit.Long(time), unit) :: args
      case _ => args

  extension (self: Pre | AST)(using id: => String, ^ : (Enumerator.Generator, Term.Name))

    def emitʹ: List[Enumerator] =

      self match

        case ∥(operand) =>
          operand.emitʹ

        case it @ `.`(?:(_, _, None)) =>
          def cases(sum: +): Term =
            sum match
              case +(∥(`.`(?:(((lhs, rhs), mismatch), t, None)))) =>
                if mismatch
                then
                  `if * then … else …`(====(lhs, rhs), `_ <- Stream.eval(*)`(`π-exclude[F]`(t.enabled)), cases(t))
                else
                  `if * then … else …`(====(lhs, rhs), cases(t), `_ <- Stream.eval(*)`(`π-exclude[F]`(t.enabled)))
              case _ =>
                sum.emit

          `_ <- *`(cases(`+`(∥(it))))

        case _ => ???

    def emit(implicit _pace: Option[(Long, String)] = None): List[Enumerator] =

      var * = List[Enumerator]()

      self match

        // SUMMATION ///////////////////////////////////////////////////////////

        case ∅() =>

        case +(operand) =>
          * = operand.emit

        case it: + if it.choices.forall { case ∥(`.`(?:(_, _, None))) => true case _ => false } =>

          val sfs = it.choices.foldRight(List[Term]())(_.emitʹ :: _)

          * = `_ <- *`(`List( *, … ).parSequence`(sfs*))

        case it: + =>
          val sfs = it.choices.foldRight(List[Term]())(_.emit :: _)

          * = `_ <- *`(`List( *, … ).parSequence`(sfs*))

        /////////////////////////////////////////////////////////// summation //


        // COMPOSITION /////////////////////////////////////////////////////////

        case ∥(operand) =>
          * = operand.emit

        case it: ∥ =>
          val sfs = it.components.foldRight(List[Term]())(_.emit :: _)

          * = `_ <- *`(`List( *, … ).parSequence`(sfs*))

        ///////////////////////////////////////////////////////// composition //


        // SEQUENCE ////////////////////////////////////////////////////////////

        case `.`(end, it*) =>
          * = ((it :+ end): Seq[Pre | AST]).foldLeft(*)(_ ::: _.emit)

        //////////////////////////////////////////////////////////// sequence //


        // RESTRICTION | PREFIXES //////////////////////////////////////////////

        case ν(names*) =>
          * = names.map { it => `* <- *`(it -> `*[F]`("ν")) }.toList

        case it @ τ(r, Some((Left(enums), _))) =>
          * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(`*[F]`("τ"), Term.ArgClause(Nil)), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                  Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)))
          * = * ::: `Stream.eval(…)`(enums)

        case it @ τ(r, Some((Right(term), _))) =>
          * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(Term.Apply(`*[F]`("τ"), Term.ArgClause(Nil)), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                             Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                  Term.ArgClause(term :: Nil)))

        case it @ τ(r, _) =>
          * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(`*[F]`("τ"), Term.ArgClause(Nil)), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                  Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)))


        case it @ π(dir, λ(Symbol(ch)), λ(Symbol(par)), Some("ν"), r, code) =>

          code match
            case Some((Left(enums), _)) =>
              val expr: Term = enums
              * = `* <- *`(par -> Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(ch, "π"), "(ν)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                                   Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                        Term.ArgClause(\(s"π-$dir") :: Nil)),
                                             Term.ArgClause(expr :: Nil)))
            case Some((Right(term), _)) =>
              val expr = term
              * = `* <- *`(par -> Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(ch, "π"), "(ν)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                                   Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                        Term.ArgClause(\(s"π-$dir") :: Nil)),
                                             Term.ArgClause(expr :: Nil)))
            case _ =>
              * = `* <- *`(par -> Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(ch, "π"), "(ν)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                        Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                             Term.ArgClause(\(s"π-$dir") :: Nil)))

        case it @ π(dir, λ(Symbol(ch)), arg @ λ(_: Term), None, r, code) =>
 
          val n = (_pace, code) match
            case (None, None)       => Term.ArgClause(Lit.Int(1) :: Nil)
            case (Some(_), None)    => Term.ArgClause(Lit.Int(2) :: Nil)
            case (None, Some(_))    => Term.ArgClause(Lit.Int(3) :: Nil)
            case (Some(_), Some(_)) => Term.ArgClause(Lit.Int(4) :: Nil)

          code match
            case Some((Left(enums), _)) =>
              val expr: Term = enums
              * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(ch, "π"), "(*)"), n), Term.ArgClause(rate(r.get) :: pace(arg.toTerm :: Nil))),
                                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                 Term.ArgClause(\(s"π-$dir") :: Nil)),
                                      Term.ArgClause(expr :: Nil)))
            case Some((Right(term), _)) =>
              val expr = term
              * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(ch, "π"), "(*)"), n), Term.ArgClause(rate(r.get) :: pace(arg.toTerm :: Nil))),
                                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                 Term.ArgClause(\(s"π-$dir") :: Nil)),
                                      Term.ArgClause(expr :: Nil)))
            case _ =>
              * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(ch, "π"), "(*)"), n), Term.ArgClause(rate(r.get) :: pace(arg.toTerm :: Nil))),
                                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                      Term.ArgClause(\(s"π-$dir") :: Nil)))

        case it @ π(dir, λ(Symbol(ch)), arg, None, r, code) =>

          code match
            case Some((Left(enums), _)) =>
              val expr: Term = enums
              * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(ch, "π"), Term.ArgClause(rate(r.get) :: pace(arg.toTerm :: Nil))),
                                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                 Term.ArgClause(\(s"π-$dir") :: Nil)),
                                      Term.ArgClause(expr :: Nil)))
            case Some((Right(term), _)) =>
              val expr = term
              * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(ch, "π"), Term.ArgClause(rate(r.get) :: pace(arg.toTerm :: Nil))),
                                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                 Term.ArgClause(\(s"π-$dir") :: Nil)),
                                      Term.ArgClause(expr :: Nil)))
            case _ =>
              * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(Term.Select(ch, "π"), Term.ArgClause(rate(r.get) :: pace(arg.toTerm :: Nil))),
                                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                      Term.ArgClause(\(s"π-$dir") :: Nil)))

        case it @ π(dir, λ(Symbol(ch)), λ @ λ(Symbol(arg)), Some(_), r, code) =>

          val par = if λ.`type`.isDefined then id else arg

          code match
            case Some((Right(term), _)) =>
              val expr = term
              * = `* <- *`(par -> Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(ch, "π"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                                   Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                        Term.ArgClause(\(s"π-$dir") :: Nil)),
                                             Term.ArgClause(expr :: Nil)))
            case _ =>
              * = `* <- *`(par -> Term.Apply(Term.Apply(Term.Apply(Term.Select(ch, "π"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                        Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                             Term.ArgClause(\(s"π-$dir") :: Nil)))

          λ.`type` match
            case Some((tpe, Some(refined))) =>
              * :+= `* = *: * …`(arg, par, tpe, refined)
            case Some((tpe, _)) =>
              * :+= `* = *: *`(arg, par, tpe)
            case _ =>

        case π(dir, λ(Symbol(ch)), λ(params: List[`λ`]), Some(cons), _, code) =>
          val args = params.map {
            case λ @ λ(Symbol(_)) if λ.`type`.isDefined => id
            case λ(Symbol(par)) => par
          }

          * = `* :: … :: * = *`(cons -> ch, args*)

          params.zipWithIndex.foreach {
            case (λ @ λ(Symbol(arg)), i) =>
              val par = args(i)
              λ.`type` match
                case Some((tpe, Some(refined))) =>
                  * :+= `* = *: * …`(arg, par, tpe, refined)
                case Some((tpe, _)) =>
                  * :+= `* = *: *`(arg, par, tpe)
                case _ =>
          }

          code match
            case Some((Right(term), _)) =>
              * :+= `_ <- Stream.eval(*)`(term)
            case _ =>

        case _: π => ??? // caught by parser

        case it @ ζ(cap, name, _, r, code) =>

          code match
            case Some((Left(enums), _)) =>
              val expr: Term = enums
              * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(name, "ζ"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                 Term.ArgClause(\(s"π-$cap") :: Nil)),
                                      Term.ArgClause(expr :: Nil)))
            case Some((Right(term), _)) =>
              val expr = term
              * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(name, "ζ"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                 Term.ArgClause(\(s"π-$cap") :: Nil)),
                                      Term.ArgClause(expr :: Nil)))
            case _ =>
              * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(Term.Select(name, "ζ"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                      Term.ArgClause(\(s"π-$cap") :: Nil)))

        ////////////////////////////////////////////// restriction | prefixes //


        // (MIS)MATCH | IF THEN ELSE | ELVIS OPERATOR //////////////////////////

        case ?:(((lhs, rhs), mismatch), t, f) =>
          * = f.fold(`_ <- Stream.eval(*)`(`π-exclude[F]`(t.enabled)): List[Enumerator])(_.emit)

          if mismatch
          then
            * = `_ <- *`(`if * then … else …`(====(lhs, rhs), *, t.emit))
          else
            * = `_ <- *`(`if * then … else …`(====(lhs, rhs), t.emit, *))

        ////////////////////////// (mis)match | if then else | elvis operator //


        // (UNIT) REPLICATION //////////////////////////////////////////////////

        case !(Int.MinValue, given Option[(Long, String)], Some(it @ π(dir, λ(Symbol(ch)), λ(Symbol(par)), Some("ν"), r, code)), sum) =>

          code match
            case Some((Left(enums), _)) =>
              val expr: Term = enums
              * = `* <- *`(par -> Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Select(ch, "π"), "(!)"), "(ν)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                                   Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                        Term.ArgClause(\(s"π-$dir") :: Nil)),
                                             Term.ArgClause(expr :: Nil)))
            case Some((Right(term), _)) =>
              val expr = term
              * = `* <- *`(par -> Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Select(ch, "π"), "(!)"), "(ν)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                                   Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                        Term.ArgClause(\(s"π-$dir") :: Nil)),
                                             Term.ArgClause(expr :: Nil)))
            case _ =>
              * = `* <- *`(par -> Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Select(ch, "π"), "(!)"), "(ν)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                        Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                             Term.ArgClause(\(s"π-$dir") :: Nil)))

          * = * ::: sum.emit()

        case !(Int.MinValue, given Option[(Long, String)], Some(it @ π(dir, λ(Symbol(ch)), λ @ λ(Symbol(arg)), Some(_), r, code)), sum) =>
          val par = if λ.`type`.isDefined then id else arg

          code match
            case Some((Right(term), _)) =>
              val expr = term
              * = `* <- *`(par -> Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(ch, "π"), "(!)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                                   Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                        Term.ArgClause(\(s"π-$dir") :: Nil)),
                                             Term.ArgClause(expr :: Nil)))
            case _ =>
              * = `* <- *`(par -> Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(ch, "π"), "(!)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                        Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                             Term.ArgClause(\(s"π-$dir") :: Nil)))

          λ.`type` match
            case Some((tpe, Some(refined))) =>
              * :+= `* = *: * …`(arg, par, tpe, refined)
            case Some((tpe, _)) =>
              * :+= `* = *: *`(arg, par, tpe)
            case _ =>

          * = * ::: sum.emit()

        case !(Int.MinValue, _pace @ given Option[(Long, String)], Some(it @ π(dir, λ(Symbol(ch)), arg @ λ(_: Term), None, r, code)), sum) =>
 
          val n = (_pace, code) match
            case (None, None)       => Term.ArgClause(Lit.Int(1) :: Nil)
            case (Some(_), None)    => Term.ArgClause(Lit.Int(2) :: Nil)
            case (None, Some(_))    => Term.ArgClause(Lit.Int(3) :: Nil)
            case (Some(_), Some(_)) => Term.ArgClause(Lit.Int(4) :: Nil)

          code match
            case Some((Left(enums), _)) =>
              val expr: Term = enums
              * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Select(ch, "π"), "(!)"), "(*)"), n), Term.ArgClause(rate(r.get) :: pace(arg.toTerm :: Nil))),
                                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                 Term.ArgClause(\(s"π-$dir") :: Nil)),
                                      Term.ArgClause(expr :: Nil)))
            case Some((Right(term), _)) =>
              val expr = term
              * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Select(ch, "π"), "(!)"), "(*)"), n), Term.ArgClause(rate(r.get) :: pace(arg.toTerm :: Nil))),
                                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                 Term.ArgClause(\(s"π-$dir") :: Nil)),
                                      Term.ArgClause(expr :: Nil)))
            case _ =>
              * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Select(ch, "π"), "(!)"), "(*)"), n), Term.ArgClause(rate(r.get) :: pace(arg.toTerm :: Nil))),
                                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                      Term.ArgClause(\(s"π-$dir") :: Nil)))

          * = * ::: sum.emit()

        case !(Int.MinValue, given Option[(Long, String)], Some(it @ π(dir, λ(Symbol(ch)), arg, None, r, code)), sum) =>

          code match
            case Some((Left(enums), _)) =>
              val expr: Term = enums
              * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(ch, "π"), "(!)"), Term.ArgClause(rate(r.get) :: pace(arg.toTerm :: Nil))),
                                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                 Term.ArgClause(\(s"π-$dir") :: Nil)),
                                      Term.ArgClause(expr :: Nil)))
            case Some((Right(term), _)) =>
              val expr = term
              * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(ch, "π"), "(!)"), Term.ArgClause(rate(r.get) :: pace(arg.toTerm :: Nil))),
                                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                 Term.ArgClause(\(s"π-$dir") :: Nil)),
                                      Term.ArgClause(expr :: Nil)))
            case _ =>
              * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(ch, "π"), "(!)"), Term.ArgClause(rate(r.get) :: pace(arg.toTerm :: Nil))),
                                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                      Term.ArgClause(\(s"π-$dir") :: Nil)))

          * = * ::: sum.emit()

        case !(Int.MinValue, given Option[(Long, String)], Some(it @ τ(r, code)), sum) =>

          code match
            case Some((Left(enums), _)) =>
              * = `_ <- *`(Term.Apply(Term.Apply(Term.Select(Term.Apply(`*[F]`("τ"), Term.ArgClause(Nil)), "(!)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                      Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)))
              * = * ::: `Stream.eval(…)`(enums)
            case Some((Right(term), _)) =>
              val expr = term
              * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Apply(`*[F]`("τ"), Term.ArgClause(Nil)), "(!)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                      Term.ArgClause(expr :: Nil)))
            case _ =>
              * = `_ <- *`(Term.Apply(Term.Apply(Term.Select(Term.Apply(`*[F]`("τ"), Term.ArgClause(Nil)), "(!)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                      Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)))

          * = * ::: sum.emit()

        case !(Int.MinValue, given Option[(Long, String)], Some(it @ ζ(cap, name, _, r, code)), sum) =>

          code match
            case Some((Left(enums), _)) =>
              val expr: Term = enums
              * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(name, "ζ"), "(!)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                 Term.ArgClause(\(s"π-$cap") :: Nil)),
                                      Term.ArgClause(expr :: Nil)))
            case Some((Right(term), _)) =>
              val expr = term
              * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(name, "ζ"), "(!)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                 Term.ArgClause(\(s"π-$cap") :: Nil)),
                                      Term.ArgClause(expr :: Nil)))
            case _ =>
              * = `_ <- *`(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(name, "ζ"), "(!)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                      Term.ArgClause(\(s"π-$cap") :: Nil)))

          * = * ::: sum.emit()

        // (MODULO) REPLICATION ////////////////////////////////////////////////

        case !(parallelism, given Option[(Long, String)], Some(it @ π(dir, λ(Symbol(ch)), λ(Symbol(par)), Some("ν"), r, code)), sum) if parallelism < -1 =>

          code match
            case Some((Left(enums), _)) =>
              val expr: Term = enums
              * = `* <- +`(par, -parallelism,
                           Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Select(Term.Select(ch, "π"), "(!)"), "(+)"), "(ν)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                 Term.ArgClause(\(s"π-$dir") :: Nil)),
                                      Term.ArgClause(expr :: Nil)),
                                 sum.emit())
            case Some((Right(term), _)) =>
              val expr = term
              * = `* <- +`(par, -parallelism,
                           Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Select(Term.Select(ch, "π"), "(!)"), "(+)"), "(ν)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                 Term.ArgClause(\(s"π-$dir") :: Nil)),
                                      Term.ArgClause(expr :: Nil)),
                           sum.emit())
            case _ =>
              * = `* <- +`(par, -parallelism,
                           Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Select(Term.Select(ch, "π"), "(!)"), "(+)"), "(ν)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                      Term.ArgClause(\(s"π-$dir") :: Nil)),
                           sum.emit())

        case !(parallelism, given Option[(Long, String)], Some(it @ π(dir, λ(Symbol(ch)), λ @ λ(Symbol(arg)), Some(_), r, code)), sum) if parallelism < -1 =>
          val par = if λ.`type`.isDefined then id else arg

          val `val` =
            λ.`type` match
              case Some((tpe, Some(refined))) =>
                `* = *: * …`(arg, par, tpe, refined) :: Nil
              case Some((tpe, _)) =>
                `* = *: *`(arg, par, tpe) :: Nil
              case _ =>
                Nil

          code match
            case Some((Right(term), _)) =>
              val expr = term
              * = `* <- +`(par, -parallelism,
                           Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Select(ch, "π"), "(!)"), "(+)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                 Term.ArgClause(\(s"π-$dir") :: Nil)),
                                      Term.ArgClause(expr :: Nil)),
                           `val` ::: sum.emit())
            case _ =>
              * = `* <- +`(par, -parallelism,
                           Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Select(ch, "π"), "(!)"), "(+)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                      Term.ArgClause(\(s"π-$dir") :: Nil)),
                           `val` ::: sum.emit())

        case !(parallelism, _pace @ given Option[(Long, String)], Some(it @ π(dir, λ(Symbol(ch)), arg @ λ(_: Term), None, r, code)), sum) if parallelism < -1 =>

          val n = (_pace, code) match
            case (None, None)       => Term.ArgClause(Lit.Int(1) :: Nil)
            case (Some(_), None)    => Term.ArgClause(Lit.Int(2) :: Nil)
            case (None, Some(_))    => Term.ArgClause(Lit.Int(3) :: Nil)
            case (Some(_), Some(_)) => Term.ArgClause(Lit.Int(4) :: Nil)

          code match
            case Some((Left(enums), _)) =>
              val expr: Term = enums
              * = `_ <- +`(-parallelism,
                           Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Select(Term.Select(ch, "π"), "(!)"), "(+)"), "(*)"), n), Term.ArgClause(rate(r.get) :: pace(arg.toTerm :: Nil))),
                                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                 Term.ArgClause(\(s"π-$dir") :: Nil)),
                                      Term.ArgClause(expr :: Nil)),
                           sum.emit())
            case Some((Right(term), _)) =>
              val expr = term
              * = `_ <- +`(-parallelism,
                           Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Select(Term.Select(ch, "π"), "(!)"), "(+)"), "(*)"), n), Term.ArgClause(rate(r.get) :: pace(arg.toTerm :: Nil))),
                                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                 Term.ArgClause(\(s"π-$dir") :: Nil)),
                                      Term.ArgClause(expr :: Nil)),
                           sum.emit())
            case _ =>
              * = `_ <- +`(-parallelism,
                           Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Select(Term.Select(ch, "π"), "(!)"), "(+)"), "(*)"), n), Term.ArgClause(rate(r.get) :: pace(arg.toTerm :: Nil))),
                                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                      Term.ArgClause(\(s"π-$dir") :: Nil)),
                           sum.emit())

        case !(parallelism, given Option[(Long, String)], Some(it @ π(dir, λ(Symbol(ch)), arg, None, r, code)), sum) if parallelism < -1 =>

          code match
            case Some((Left(enums), _)) =>
              val expr: Term = enums
              * = `_ <- +`(-parallelism,
                           Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Select(ch, "π"), "(!)"), "(+)"), Term.ArgClause(rate(r.get) :: pace(arg.toTerm :: Nil))),
                                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                 Term.ArgClause(\(s"π-$dir") :: Nil)),
                                      Term.ArgClause(expr :: Nil)),
                           sum.emit())
            case Some((Right(term), _)) =>
              val expr = term
              * = `_ <- +`(-parallelism,
                           Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Select(ch, "π"), "(!)"), "(+)"), Term.ArgClause(rate(r.get) :: pace(arg.toTerm :: Nil))),
                                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                 Term.ArgClause(\(s"π-$dir") :: Nil)),
                                      Term.ArgClause(expr :: Nil)),
                           sum.emit())
            case _ =>
              * = `_ <- +`(-parallelism,
                           Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Select(ch, "π"), "(!)"), "(+)"), Term.ArgClause(rate(r.get) :: pace(arg.toTerm :: Nil))),
                                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                      Term.ArgClause(\(s"π-$dir") :: Nil)),
                           sum.emit())

        case !(parallelism, given Option[(Long, String)], Some(it @ τ(r, code)), sum) if parallelism < -1 =>

          code match
            case Some((Left(enums), _)) =>
              * = `_ <- +`(-parallelism,
                           Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Apply(`*[F]`("τ"), Term.ArgClause(Nil)), "(!)"), "(+)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                      Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                           `Stream.eval(…)`(enums) ::: sum.emit())
            case Some((Right(term), _)) =>
              val expr = term
              * = `_ <- +`(-parallelism,
                           Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Apply(`*[F]`("τ"), Term.ArgClause(Nil)), "(!)"), "(+)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                      Term.ArgClause(expr :: Nil)),
                                 sum.emit())
            case _ =>
              * = `_ <- +`(-parallelism,
                           Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Apply(`*[F]`("τ"), Term.ArgClause(Nil)), "(!)"), "(+)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                      Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                           sum.emit())

        case !(parallelism, given Option[(Long, String)], Some(it @ ζ(cap, name, _, r, code)), sum) if parallelism < -1 =>

          code match
            case Some((Left(enums), _)) =>
              val expr: Term = enums
              * = `_ <- +`(-parallelism,
                           Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Select(name, "ζ"), "(!)"), "(+)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                 Term.ArgClause(\(s"π-$cap") :: Nil)),
                                      Term.ArgClause(expr :: Nil)),
                           sum.emit())
            case Some((Right(term), _)) =>
              val expr = term
              * = `_ <- +`(-parallelism,
                           Term.Apply(Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Select(name, "ζ"), "(!)"), "(+)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                                 Term.ArgClause(\(s"π-$cap") :: Nil)),
                                      Term.ArgClause(expr :: Nil)),
                           sum.emit())
            case _ =>
              * = `_ <- +`(-parallelism,
                           Term.Apply(Term.Apply(Term.Apply(Term.Select(Term.Select(Term.Select(name, "ζ"), "(!)"), "(+)"), Term.ArgClause(rate(r.get) :: pace(Nil))),
                                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                      Term.ArgClause(\(s"π-$cap") :: Nil)),
                           sum.emit())

        // [SIZED] REPLICATION /////////////////////////////////////////////////

        case !(parallelism, given Option[(Long, String)], Some(π @ π(_, _, λ @ λ(Symbol(arg)), Some(_), _, _)), sum) =>
          val par = if λ.`type`.isDefined then id else arg

          val υidυ = id

          val sem = if parallelism < 0 then null else id

          val πʹ = if λ.`type`.isDefined then π.cc(name = λ.copy()(using None))() else π

          val `!.π⋯` =
            if parallelism < 0
            then
              πʹ.emit :+ ^._1 :+ `_ <- *`(Term.Apply(Term.Apply(\(υidυ), Term.ArgClause(arg :: Nil)),
                                                     Term.ArgClause(^._2 :: Nil, Some(Mod.Using()))))
            else
              `_ <- *.acquire`(sem) :: `? <- *.ifEmpty(….release)`(πʹ.emit, sem) ::: ^._1 :: `_ <- *`(Term.Apply(Term.Apply(\(υidυ), Term.ArgClause(arg :: Nil)),
                                                                                                                 Term.ArgClause(^._2 :: Nil, Some(Mod.Using()))))

          val `val` =
            λ.`type` match
              case Some((tpe, Some(refined))) =>
                `val * = *: * …`(arg, par, tpe, refined) :: Nil
              case Some((tpe, _)) =>
                `val * = *: *`(arg, par, tpe) :: Nil
              case _ => Nil

          val wrap = { (body: Term) => Term.Block(`val` :+ body) }

          val body =
            `List( *, … ).parSequence`(
              if parallelism < 0
              then sum.emit()
              else sum.emit() :+ `_ <- *.release`(sem),
              `!.π⋯`
            )

          if parallelism < 0
          then
            * = `* <- *`(υidυ -> `\\.\\\\ { def *(*: ()[F]): String ?=> \\[F, Unit] = …; * }`(υidυ -> par, wrap(body))) :: `!.π⋯`
          else
            * = `* <- Semaphore(…)`(sem, parallelism) ::
                `* <- *`(υidυ -> `\\.\\\\ { def *(*: ()[F]): String ?=> \\[F, Unit] = …; * }`(υidυ -> par, wrap(body))) :: `!.π⋯`

        case !(parallelism, given Option[(Long, String)], Some(μ), sum) =>
          val υidυ = id

          val sem = if parallelism < 0 then null else id

          val `!.μ⋯` =
            if parallelism < 0
            then
              μ.emit :+ ^._1 :+ `_ <- *`(Term.Apply(Term.Apply(\(υidυ), Term.ArgClause(Nil)),
                                                    Term.ArgClause(^._2 :: Nil, Some(Mod.Using()))))
            else
              `_ <- *.acquire`(sem) :: `? <- *.ifEmpty(….release)`(μ.emit, sem) ::: ^._1 :: `_ <- *`(Term.Apply(Term.Apply(\(υidυ), Term.ArgClause(Nil)),
                                                                                                                Term.ArgClause(^._2 :: Nil, Some(Mod.Using()))))

          val body =
            `List( *, … ).parSequence`(
              if parallelism < 0
              then sum.emit()
              else sum.emit() :+ `_ <- *.release`(sem),
              `!.μ⋯`
            )

          if parallelism < 0
          then
            * = `* <- *`(υidυ -> `\\.\\\\ { def *(): String ?=> \\[F, Unit] = …; * }`(υidυ, body)) :: `!.μ⋯`
          else
            * = `* <- Semaphore(…)`(sem, parallelism) ::
                `* <- *`(υidυ -> `\\.\\\\ { def *(): String ?=> \\[F, Unit] = …; * }`(υidυ, body)) :: `!.μ⋯`

        case _ : ! => ??? // caught by 'parse'

        ///////////////////////////////////////////////////////// replication //


        // AMBIENT /////////////////////////////////////////////////////////////

        case `[]`(label, sum) =>
          val labelʹ = label
            .map { it => Term.Apply(\("Some"), Term.ArgClause(Lit.String(it) :: Nil)) }
            .getOrElse(\("None"))

          * = `_ <- Stream.eval(*)`(Term.Apply(Term.Select(\("}{"), \("}{")), Term.ArgClause(\(")(") :: labelʹ :: Nil)))

          * = `_ <- *`(`List( *, … ).parSequence`(* ::: sum.emit))

        ///////////////////////////////////////////////////////////// ambient //


        // INSTANTIATION ///////////////////////////////////////////////////////

        case `⟦⟧`(Definition(_, _, _, variables, _), sum, _, pointers) =>
          * = (variables zip pointers)
            .map(_.name -> _.name)
            .map(Pat.Var(_) -> _)
            .map(Enumerator.Val(_, _))
            .toList

          * = * ::: sum.emit

        case _: `{}` => ???

        /////////////////////////////////////////////////////// instantiation //


        // INVOCATION //////////////////////////////////////////////////////////

        case `(*)`(identifier, params*) =>
          val args = params.map(_.toTerm).toList

          * = ^._1 :: `_ <- *`(Term.Apply(Term.Apply(Term.Apply(\(identifier), Term.ArgClause(\(")(") :: \("}{") :: Nil)), Term.ArgClause(args)),
                                          Term.ArgClause(^._2 :: Nil, Some(Mod.Using()))))

        ////////////////////////////////////////////////////////// invocation //

      flatify(*).toList


  final class Main:

    implicit private def `*[F]`(* : List[Enumerator]): Term =
      if *.nonEmpty then `for *[F] yield ()`(* *)
      else \(`_ <- \\.unit`)

    def apply(prog: List[Bind]): List[Stat] =
      val id = new helper.υidυ

      extension (self: Term)
        def reset: self.type =
          id.reset
          val _ = id()
          self

      val `^-υidυ` = id()

      given (Enumerator.Generator, Term.Name) =
        (`* <- Stream.eval(*)`(`^-υidυ` -> Term.ApplyType(\("π-uuid"), Type.ArgClause(\\("F") :: Nil))), \(`^-υidυ`))

      prog
        .map(_ -> _.emit(using id()).reset)
        .map(_.swap)
        .map(defn(_)(_))
