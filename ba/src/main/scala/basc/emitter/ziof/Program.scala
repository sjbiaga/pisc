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
package ziof

import scala.meta.*
import dialects.Scala3

import parser.Calculus.*
import parser.Encoding.*
import ziof.Meta.*


object Program:

  given (Int => (Int, Int)) = { _ => (0, 0) }

  private def pace(args: List[Term])(using pace: Option[(Long, String)]) =
    pace match
      case Some((time, unit)) => Term.Select(Lit.Long(time), unit) :: args
      case _ => args

  extension (self: Pre)(using id: => String)

    def emit(* : List[Enumerator])(using ifNull: Term = `ZIO.yieldNow`): Term =

      self match

        // PREFIXES ////////////////////////////////////////////////////////////

        case it @ τ(r, Some((Left(enums), _))) =>
          `*.flatMap { null else … }`(Term.Apply(
                                        Term.Apply(\("τ"),
                                                   Term.ArgClause(rate(r.get) :: Nil)),
                                        Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                      enums ::: *)

        case it @ τ(r, Some((Right(term), _))) =>
          `*.flatMap { null else … }`(Term.Apply(
                                        Term.Apply(\("τ"),
                                                   Term.ArgClause(rate(r.get) :: Nil)),
                                        Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                      `_ <- ZIO { * }`(term) :: *)

        case it @ τ(r, _) =>
          `*.flatMap { null else … }`(Term.Apply(
                                        Term.Apply(\("τ"),
                                                   Term.ArgClause(rate(r.get) :: Nil)),
                                        Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                                      *)


        case it @ π(dir, λ(Symbol(ch)), arg @ λ(_: Term), None, r, code) =>
          code match
            case Some((Left(enums), _)) =>
              val expr: Term = enums
              `*.flatMap { null else … }`(Term.Apply(
                                            Term.Apply(
                                              Term.Apply(
                                                Term.Apply(\(ch), Term.ArgClause(Lit.Boolean(true) :: Nil)),
                                                Term.ArgClause(rate(r.get) :: arg.toTerm :: Nil)),
                                              Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$dir") :: Nil)
                                            ),
                                            Term.ArgClause(expr::Nil)),
                                          *)
            case Some((Right(term), _)) =>
              val expr: Term = `_ <- ZIO { * }`(term)
              `*.flatMap { null else … }`(Term.Apply(
                                            Term.Apply(
                                              Term.Apply(
                                                Term.Apply(\(ch), Term.ArgClause(Lit.Boolean(true) :: Nil)),
                                                Term.ArgClause(rate(r.get) :: arg.toTerm :: Nil)),
                                              Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$dir") :: Nil)
                                            ),
                                            Term.ArgClause(expr::Nil)),
                                          *)
            case _ =>
              `*.flatMap { null else … }`(Term.Apply(
                                            Term.Apply(
                                              Term.Apply(\(ch), Term.ArgClause(Lit.Boolean(false) :: Nil)),
                                              Term.ArgClause(rate(r.get) :: arg.toTerm :: Nil)),
                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$dir") :: Nil)),
                                          *)

        case it @ π(dir, λ(Symbol(ch)), arg, None, r, code) =>
          code match
            case Some((Left(enums), _)) =>
              val expr: Term = enums
              `*.flatMap { null else … }`(Term.Apply(
                                            Term.Apply(
                                              Term.Apply(\(ch), Term.ArgClause(rate(r.get) :: arg.toTerm :: Nil)),
                                              Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$dir") :: Nil)
                                            ),
                                            Term.ArgClause(expr::Nil)),
                                          *)
            case Some((Right(term), _)) =>
              val expr: Term = `_ <- ZIO { * }`(term)
              `*.flatMap { null else … }`(Term.Apply(
                                            Term.Apply(
                                              Term.Apply(\(ch), Term.ArgClause(rate(r.get) :: arg.toTerm :: Nil)),
                                              Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$dir") :: Nil)
                                            ),
                                            Term.ArgClause(expr::Nil)),
                                          *)
            case _ =>
              `*.flatMap { null else … }`(Term.Apply(
                                            Term.Apply(\(ch), Term.ArgClause(rate(r.get) :: arg.toTerm :: Nil)),
                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$dir") :: Nil)),
                                          *)

        case it @ π(_, λ(Symbol(ch)), λ(Symbol(par)), Some("ν"), _, _) =>
          val parʹ = if ch == par then id else par
          val ** = if ch == par then `* <- \\.\\\\(*)`(par -> parʹ) else `_ <- \\.unit`
          `for * yield ()`(
            `* <- *`(parʹ -> "ν"),
            `_ <- *`(it.cc(name = λ(Symbol(parʹ)), polarity = None)().emit(** :: *))
          )

        case it @ π(dir, λ(Symbol(ch)), λ @ λ(Symbol(arg)), Some(_), r, code) =>
          val par = if λ.`type`.isDefined then id else arg

          val ** =
            λ.`type` match
              case Some((tpe, Some(refined))) =>
                `* = *: * …`(arg, par, tpe, refined) :: *
              case Some((tpe, _)) =>
                `* = *: *`(arg, par, tpe) :: *
              case _ =>
                *

          code match
            case Some((Right(term), _)) =>
              `*.flatMap { null else … }`(Term.Apply(Term.Apply(Term.Apply(\(ch), Term.ArgClause(rate(r.get) :: Nil)),
                                                                Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$dir") :: Nil)), Term.ArgClause(term::Nil)),
                                          **)(par)

            case _ =>
              `*.flatMap { null else … }`(Term.Apply(Term.Apply(\(ch), Term.ArgClause(rate(r.get) :: Nil)),
                                                     Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$dir") :: Nil)),
                                          **)(par)

        case it @ ζ(cap, name, _, r, code) =>
          code match
            case Some((Left(enums), _)) =>
              val expr: Term = enums
              `*.flatMap { null else … }`(Term.Apply(
                                            Term.Apply(
                                              Term.Apply(\(name), Term.ArgClause(rate(r.get) :: Nil)),
                                              Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$cap") :: Nil)),
                                            Term.ArgClause(expr::Nil)),
                                          *)
            case Some((Right(term), _)) =>
              val expr: Term = `_ <- ZIO { * }`(term)
              `*.flatMap { null else … }`(Term.Apply(
                                            Term.Apply(
                                              Term.Apply(\(name), Term.ArgClause(rate(r.get) :: Nil)),
                                              Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$cap") :: Nil)),
                                            Term.ArgClause(expr::Nil)),
                                          *)
            case _ =>
              `*.flatMap { null else … }`(Term.Apply(
                                            Term.Apply(\(name), Term.ArgClause(rate(r.get) :: Nil)),
                                            Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$cap") :: Nil)),
                                          *)

        case _ => ??? // caught by parser

        //////////////////////////////////////////////////////////// prefixes //


  extension (self: AST)(using id: => String, ^ : (Enumerator.Generator, Term.Name))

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
                  `if * then … else …`(====(lhs, rhs), `_ <- *`(`π-exclude`(t.enabled)), cases(t))
                else
                  `if * then … else …`(====(lhs, rhs), cases(t), `_ <- *`(`π-exclude`(t.enabled)))
              case _ =>
                sum.emit

          `_ <- *`(cases(`+`(∥(it))))

        case _ => ???

    def emit: List[Enumerator] =

      var * = List[Enumerator]()

      self match

        // SUMMATION ///////////////////////////////////////////////////////////

        case ∅() =>

        case +(operand) =>
          * = operand.emit

        case it: + if it.choices.forall { case ∥(`.`(?:(_, _, None))) => true case _ => false } =>
          val ios = it.choices.foldRight(List[Term]())(_.emitʹ :: _)

          * = `_ <- *`(`List( *, … ).collectAllPar`(ios*))

        case it: + =>
          val ios = it.choices.foldRight(List[Term]())(_.emit :: _)

          * = `_ <- *`(`List( *, … ).collectAllPar`(ios*))

        /////////////////////////////////////////////////////////// summation //


        // COMPOSITION /////////////////////////////////////////////////////////

        case ∥(operand) =>
          * = operand.emit

        case it: ∥ =>
          val ios = it.components.foldRight(List[Term]())(_.emit :: _)

          * = `_ <- *`(`List( *, … ).collectAllPar`(ios*))

        ///////////////////////////////////////////////////////// composition //


        // SEQUENCE ////////////////////////////////////////////////////////////

        case `.`(end, ps*) =>

          * = ps.foldRight(end.emit) {

            case (ν(names*), ios) =>
              names.map { it => `* <- *`(it -> "ν") }.toList ::: ios

            case (π(dir, λ(Symbol(ch)), λ(params: List[`λ`]), Some(cons), _, code), ios) =>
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
                  * :+= `_ <- ZIO { * }`(term)
                case _ =>

              * ::: ios

            case (it, ios) =>
              `_ <- *`(it.emit(ios))

          }

        //////////////////////////////////////////////////////////// sequence //


        // (MIS)MATCH | IF THEN ELSE | ELVIS OPERATOR //////////////////////////

        case ?:(((lhs, rhs), mismatch), t, f) =>
          * = f.fold(`_ <- *`(`π-exclude`(t.enabled)): List[Enumerator])(_.emit)

          if mismatch
          then
            * = `_ <- *`(`if * then … else …`(====(lhs, rhs), *, t.emit))
          else
            * = `_ <- *`(`if * then … else …`(====(lhs, rhs), t.emit, *))

        ////////////////////////// (mis)match | if then else | elvis operator //


        // (MODULO) REPLICATION ////////////////////////////////////////////////

        case !(parallelism, given Option[(Long, String)], Some(it @ π(dir, λ(Symbol(ch)), λ @ λ(Symbol(arg)), Some(nu), r, code)), sum) if parallelism < -1 =>
          val par = if λ.`type`.isDefined then id else arg

          val υidυ = id

          val chʹ =
            nu match
              case "ν" => Term.Apply(\(ch), Term.ArgClause(Lit.String(nu) :: Nil))
              case _   => Term.Apply(\(ch), Term.ArgClause(Lit.Null() :: Nil))

          code match
            case Some((Left(enums), _)) =>
              val expr: Term = enums
              * = `_ <- *`(Term.Apply(
                             Term.Apply(
                               Term.Apply(
                                 Term.Apply(
                                   Term.Apply(chʹ, Term.ArgClause(Lit.Boolean(true) :: Nil)),
                                   Term.ArgClause(pace(Lit.Int(-(parallelism % Int.MaxValue)) :: rate(r.get) :: Nil))),
                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$dir") :: Nil)),
                               Term.ArgClause(expr :: Nil)),
                             Term.ArgClause(\(υidυ) :: Nil)))
            case Some((Right(term), _)) =>
              val expr = term
              * = `_ <- *`(Term.Apply(
                             Term.Apply(
                               Term.Apply(
                                 Term.Apply(
                                   Term.Apply(chʹ, Term.ArgClause(Lit.Boolean(true) :: Nil)),
                                   Term.ArgClause(pace(Lit.Int(-(parallelism % Int.MaxValue)) :: rate(r.get) :: Nil))),
                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$dir") :: Nil)),
                               Term.ArgClause(expr :: Nil)),
                             Term.ArgClause(\(υidυ) :: Nil)))
            case _ =>
              * = `_ <- *`(Term.Apply(
                             Term.Apply(
                               Term.Apply(
                                 Term.Apply(chʹ, Term.ArgClause(Lit.Boolean(false) :: Nil)),
                                 Term.ArgClause(pace(Lit.Int(-(parallelism % Int.MaxValue)) :: rate(r.get) :: Nil))),
                               Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$dir") :: Nil)),
                             Term.ArgClause(\(υidυ) :: Nil)))

          val `val` =
            λ.`type` match
              case Some((tpe, Some(refined))) =>
                `val * = *: * …`(arg, par, tpe, refined) :: Nil
              case Some((tpe, _)) =>
                `val * = *: *`(arg, par, tpe) :: Nil
              case _ => Nil

          val wrap = { (body: Term) => Term.Block(`val` :+ body) }

          * ::= `* <- *`(υidυ -> `\\.\\\\ { def *(*: ()): String ?=> UIO[Any] = …; * }`(υidυ -> par, wrap(sum.emit)))

        case !(parallelism, given Option[(Long, String)], Some(it @ π(dir, λ(Symbol(ch)), arg @ λ(_: Term), None, r, code)), sum) if parallelism < -1 =>
          val υidυ = id

          code match
            case Some((Left(enums), _)) =>
              val expr: Term = enums
              * = `_ <- *`(Term.Apply(
                             Term.Apply(
                               Term.Apply(
                                 Term.Apply(
                                   Term.Apply(
                                     Term.Apply(\(ch), Term.ArgClause(Lit.String("*") :: Nil)),
                                     Term.ArgClause(Lit.Boolean(true) :: Nil)),
                                   Term.ArgClause(pace(Lit.Int(-(parallelism % Int.MaxValue)) :: rate(r.get) :: arg.toTerm :: Nil))),
                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$dir") :: Nil)),
                               Term.ArgClause(expr :: Nil)),
                             Term.ArgClause(\(υidυ) :: Nil)))
            case Some((Right(term), _)) =>
              val expr = term
              * = `_ <- *`(Term.Apply(
                             Term.Apply(
                               Term.Apply(
                                 Term.Apply(
                                   Term.Apply(
                                     Term.Apply(\(ch), Term.ArgClause(Lit.String("*") :: Nil)),
                                     Term.ArgClause(Lit.Boolean(true) :: Nil)),
                                   Term.ArgClause(pace(Lit.Int(-(parallelism % Int.MaxValue)) :: rate(r.get) :: arg.toTerm :: Nil))),
                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$dir") :: Nil)),
                               Term.ArgClause(expr :: Nil)),
                             Term.ArgClause(\(υidυ) :: Nil)))
            case _ =>
              * = `_ <- *`(Term.Apply(
                             Term.Apply(
                               Term.Apply(
                                 Term.Apply(
                                   Term.Apply(\(ch), Term.ArgClause(Lit.String("*") :: Nil)),
                                   Term.ArgClause(Lit.Boolean(false) :: Nil)),
                                 Term.ArgClause(pace(Lit.Int(-(parallelism % Int.MaxValue)) :: rate(r.get) :: arg.toTerm :: Nil))),
                               Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$dir") :: Nil)),
                             Term.ArgClause(\(υidυ) :: Nil)))

          * ::= `* <- *`(υidυ -> `\\.\\\\ { def *(): String ?=> UIO[Any] = …; * }`(υidυ, sum.emit))

        case !(parallelism, given Option[(Long, String)], Some(it @ π(dir, λ(Symbol(ch)), arg, None, r, code)), sum) if parallelism < -1 =>
          val υidυ = id

          code match
            case Some((Left(enums), _)) =>
              val expr: Term = enums
              * = `_ <- *`(Term.Apply(
                             Term.Apply(
                               Term.Apply(
                                 Term.Apply(
                                   Term.Apply(\(ch), Term.ArgClause(Lit.Boolean(true) :: Nil)),
                                   Term.ArgClause(pace(Lit.Int(-(parallelism % Int.MaxValue)) :: rate(r.get) :: arg.toTerm :: Nil))),
                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$dir") :: Nil)),
                               Term.ArgClause(expr :: Nil)),
                             Term.ArgClause(\(υidυ) :: Nil)))
            case Some((Right(term), _)) =>
              val expr = term
              * = `_ <- *`(Term.Apply(
                             Term.Apply(
                               Term.Apply(
                                 Term.Apply(
                                   Term.Apply(\(ch), Term.ArgClause(Lit.Boolean(true) :: Nil)),
                                   Term.ArgClause(pace(Lit.Int(-(parallelism % Int.MaxValue)) :: rate(r.get) :: arg.toTerm :: Nil))),
                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$dir") :: Nil)),
                               Term.ArgClause(expr :: Nil)),
                             Term.ArgClause(\(υidυ) :: Nil)))
            case _ =>
              * = `_ <- *`(Term.Apply(
                             Term.Apply(
                               Term.Apply(
                                 Term.Apply(\(ch), Term.ArgClause(Lit.Boolean(false) :: Nil)),
                                 Term.ArgClause(pace(Lit.Int(-(parallelism % Int.MaxValue)) :: rate(r.get) :: arg.toTerm :: Nil))),
                               Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$dir") :: Nil)),
                             Term.ArgClause(\(υidυ) :: Nil)))

          * ::= `* <- *`(υidυ -> `\\.\\\\ { def *(): String ?=> UIO[Any] = …; * }`(υidυ, sum.emit))

        case !(parallelism, given Option[(Long, String)], Some(it @ ζ(cap, name, _, r, code)), sum) if parallelism < -1 =>
          val υidυ = id

          code match
            case Some((Left(enums), _)) =>
              val expr: Term = enums
              * = `_ <- *`(Term.Apply(
                             Term.Apply(
                               Term.Apply(
                                 Term.Apply(
                                   Term.Apply(
                                     Term.Apply(\(name), Term.ArgClause(Lit.String("ζ") :: Nil)),
                                     Term.ArgClause(Lit.Boolean(true) :: Nil)),
                                   Term.ArgClause(pace(Lit.Int(-(parallelism % Int.MaxValue)) :: rate(r.get) :: Nil))),
                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$cap") :: Nil)),
                               Term.ArgClause(expr :: Nil)),
                             Term.ArgClause(\(υidυ) :: Nil)))
            case Some((Right(term), _)) =>
              val expr: Term = `_ <- ZIO { * }`(term)
              * = `_ <- *`(Term.Apply(
                             Term.Apply(
                               Term.Apply(
                                 Term.Apply(
                                   Term.Apply(
                                     Term.Apply(\(name), Term.ArgClause(Lit.String("ζ") :: Nil)),
                                     Term.ArgClause(Lit.Boolean(true) :: Nil)),
                                   Term.ArgClause(pace(Lit.Int(-(parallelism % Int.MaxValue)) :: rate(r.get) :: Nil))),
                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$cap") :: Nil)),
                               Term.ArgClause(expr :: Nil)),
                             Term.ArgClause(\(υidυ) :: Nil)))
            case _ =>
              * = `_ <- *`(Term.Apply(
                             Term.Apply(
                               Term.Apply(
                                 Term.Apply(
                                   Term.Apply(\(name), Term.ArgClause(Lit.String("ζ") :: Nil)),
                                   Term.ArgClause(Lit.Boolean(false) :: Nil)),
                                 Term.ArgClause(pace(Lit.Int(-(parallelism % Int.MaxValue)) :: rate(r.get) :: Nil))),
                               Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: \(s"π-$cap") :: Nil)),
                             Term.ArgClause(\(υidυ) :: Nil)))

          * ::= `* <- *`(υidυ -> `\\.\\\\ { def *(): String ?=> UIO[Any] = …; * }`(υidυ, sum.emit))

        case !(parallelism, given Option[(Long, String)], Some(it @ τ(r, code)), sum) if parallelism < -1 =>
          val υidυ = id

          code match
            case Some((Left(enums), _)) =>
              val expr: Term = enums
              * = `_ <- *`(Term.Apply(
                             Term.Apply(
                               Term.Apply(
                                 Term.Apply(
                                   Term.Apply(\("τ"), Term.ArgClause(Lit.Boolean(true) :: Nil)),
                                   Term.ArgClause(pace(Lit.Int(-(parallelism % Int.MaxValue)) :: rate(r.get) :: Nil))),
                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                               Term.ArgClause(expr :: Nil)),
                             Term.ArgClause(\(υidυ) :: Nil)))
            case Some((Right(term), _)) =>
              val expr = term
              * = `_ <- *`(Term.Apply(
                             Term.Apply(
                               Term.Apply(
                                 Term.Apply(
                                   Term.Apply(\("τ"), Term.ArgClause(Lit.Boolean(true) :: Nil)),
                                   Term.ArgClause(pace(Lit.Int(-(parallelism % Int.MaxValue)) :: rate(r.get) :: Nil))),
                                 Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                               Term.ArgClause(expr :: Nil)),
                             Term.ArgClause(\(υidυ) :: Nil)))
            case _ =>
              * = `_ <- *`(Term.Apply(
                             Term.Apply(
                               Term.Apply(
                                 Term.Apply(\("τ"), Term.ArgClause(Lit.Boolean(false) :: Nil)),
                                 Term.ArgClause(pace(Lit.Int(-(parallelism % Int.MaxValue)) :: rate(r.get) :: Nil))),
                               Term.ArgClause(Lit.String(it.υidυ) :: \(")(") :: Nil)),
                             Term.ArgClause(\(υidυ) :: Nil)))

          * ::= `* <- *`(υidυ -> `\\.\\\\ { def *(): String ?=> UIO[Any] = …; * }`(υidυ, sum.emit))

        // [SIZED] REPLICATION /////////////////////////////////////////////////

        case !(parallelism, pace, Some(π @ π(_, _, λ @ λ(Symbol(arg)), Some(_), _, _)), sum) =>
          val par = if λ.`type`.isDefined then id else arg

          val υidυ = id

          val sem = if parallelism < 0 then null else id

          val πʹ = if λ.`type`.isDefined then π.cc(name = λ.copy()(using None))() else π

          val `!.π⋯` =
            if parallelism < 0
            then
              `_ <- *` { πʹ.emit { ^._1 :: `_ <- *`(Term.Apply(Term.Apply(\(υidυ), Term.ArgClause(arg :: Nil)),
                                                               Term.ArgClause(^._2 :: Nil, Some(Mod.Using()))))
                                 }
                       }: List[Enumerator]
            else
              `_ <- *.acquire`(sem) :: `_ <- *` { πʹ.emit { ^._1 :: `_ <- *`(Term.Apply(Term.Apply(\(υidυ), Term.ArgClause(arg :: Nil)),
                                                                                        Term.ArgClause(^._2 :: Nil, Some(Mod.Using()))))
                                                          }(using `_ <- *.release`(sem))
                                                }

          val `!⋯` = pace.map(`_ <- \\.sleep(*.…)`(_, _) :: `!.π⋯`).getOrElse(`!.π⋯`)

          val `val` =
            λ.`type` match
              case Some((tpe, Some(refined))) =>
                `val * = *: * …`(arg, par, tpe, refined) :: Nil
              case Some((tpe, _)) =>
                `val * = *: *`(arg, par, tpe) :: Nil
              case _ => Nil

          val wrap = { (body: Term) => Term.Block(`val` :+ body) }

          val body =
            `List( *, … ).collectAllPar`(
              if parallelism < 0
              then sum.emit
              else sum.emit :+ `_ <- *.release`(sem),
              `!⋯`
            )

          if parallelism < 0
          then
            * = `* <- *`(υidυ -> `\\.\\\\ { def *(*: ()): String ?=> UIO[Any] = …; * }`(υidυ -> par, wrap(body))) :: `!.π⋯`
          else
            * = `* <- Semaphore(…)`(sem, parallelism) ::
                `* <- *`(υidυ -> `\\.\\\\ { def *(*: ()): String ?=> UIO[Any] = …; * }`(υidυ -> par, wrap(body))) :: `!.π⋯`

        case !(parallelism, pace, Some(μ), sum) =>
          val υidυ = id

          val sem = if parallelism < 0 then null else id

          val `!.μ⋯` =
            if parallelism < 0
            then
              `_ <- *` { μ.emit { ^._1 :: `_ <- *`(Term.Apply(Term.Apply(\(υidυ), Term.ArgClause(Nil)),
                                                              Term.ArgClause(^._2 :: Nil, Some(Mod.Using()))))
                                }
                       }: List[Enumerator]
            else
              `_ <- *.acquire`(sem) :: `_ <- *` { μ.emit { ^._1 :: `_ <- *`(Term.Apply(Term.Apply(\(υidυ), Term.ArgClause(Nil)),
                                                                                       Term.ArgClause(^._2 :: Nil, Some(Mod.Using()))))
                                                         }(using `_ <- *.release`(sem))
                                                }

          val `!⋯` = pace.map(`_ <- \\.sleep(*.…)`(_, _) :: `!.μ⋯`).getOrElse(`!.μ⋯`)

          val body =
            `List( *, … ).collectAllPar`(
              if parallelism < 0
              then sum.emit
              else sum.emit :+ `_ <- *.release`(sem),
              `!⋯`
            )

          if parallelism < 0
          then
            * = `* <- *`(υidυ -> `\\.\\\\ { def *(): String ?=> UIO[Any] = …; * }`(υidυ, body)) :: `!.μ⋯`
          else
            * = `* <- Semaphore(…)`(sem, parallelism) ::
                `* <- *`(υidυ -> `\\.\\\\ { def *(): String ?=> UIO[Any] = …; * }`(υidυ, body)) :: `!.μ⋯`

        case _ : ! => ??? // caught by 'parse'

        ///////////////////////////////////////////////////////// replication //


        // AMBIENT /////////////////////////////////////////////////////////////

        case `[]`(label, sum) =>
          val labelʹ = label
            .map { it => Term.Apply(\("Some"), Term.ArgClause(Lit.String(it) :: Nil)) }
            .getOrElse(\("None"))

          * = `_ <- *`(Term.Apply(Term.Select(\("}{"), \("}{")), Term.ArgClause(\(")(") :: labelʹ :: Nil)))

          * = `_ <- *`(`List( *, … ).collectAllPar`(* ::: sum.emit))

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

          * = ^._1 :: `_ <- *`(Term.Apply(Term.Apply(Term.Apply(\(identifier), Term.ArgClause(\(")(") :: Nil)), Term.ArgClause(args)),
                                          Term.ArgClause(^._2 :: Nil, Some(Mod.Using()))))

        ////////////////////////////////////////////////////////// invocation //

      flatify(*).toList


  final class Main:

    def apply(prog: List[Bind]): List[Stat] =
      val id = new helper.υidυ

      extension (self: Term)
        def reset: self.type =
          id.reset
          val _ = id()
          self

      val `^-υidυ` = id()

      given (Enumerator.Generator, Term.Name) =
        (`* <- *`(`^-υidυ` -> \("π-uuid")), \(`^-υidυ`))

      prog
        .map(_ -> _.emit(using id()).reset)
        .map(_.swap)
        .map(defn(_)(_))
