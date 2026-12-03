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

import _root_.scala.collection.immutable.{ List, Map, Set }
import _root_.scala.Option.{ unless, when }

import _root_.cats.effect.std.Semaphore
import _root_.zio.interop.catz.generic.*
import _root_.zio.{ durationInt, Cause, Exit, ExitCode, Fiber, Promise, Queue, Ref, Semaphore => SemaphoreZIO, UIO, ZIO }
import _root_.zio.concurrent.CyclicBarrier
import _root_.zio.stm.TSemaphore

import `Π-dump`.*
import `Π-stats`.*


package object `Π-loop`:

  import sΠ.{ `Π-Map`, `Π-Set`, Ordʹ, `π-$`, `π-ζ`, `)(`, `{}`, `()`, `}{` }


  type <> = (Double, CyclicBarrier, Fiber[Nothing, Unit], Ref[`()`])

  type ++ = ((Promise[Nothing, Option[<>]], Ref[Promise[Nothing, Option[<>]]]), (`)(`, Ordʹ))
  type + = (++, (`{}`, Option[Either[Unit, Ref[`()`]]], Rate))

  type % = Ref.Synchronized[Map[String, Int | (Boolean, +)]]

  type !! = Promise[Nothing, Unit]
  type ! = Promise[Nothing, ExitCode]

  type &| = Ref[Long]

  type / = Queue[((String, String), +)]

  type \ = UIO[Unit] => UIO[Unit]

  type ++++ = (Double, (`{}`, Ref[`()`]), (++, ++))
  type ** = Queue[List[((String, String), ++++)]]

  type * = Semaphore[UIO]

  type ^ = SemaphoreZIO


  final case class `Π-Parameters`(address: String,
                                  parallelism: Int,
                                  threshold: Int,
                                  timeout: Int,
                                  exit: Boolean,
                                  plugins: Set[String],
                                  snapshot: Boolean,
                                  causal: Boolean = false)

  final case class Feedback(paramsRP: Ref[Promise[Nothing, `Π-Parameters`]],
                            paramsR: Ref[`Π-Parameters`],
                            tracesR: Ref[Boolean],
                            keyByR: Ref[Boolean],
                            lastR: Ref[(Long, Double)],
                            pauseRP_stopR_exitRP: Ref.Synchronized[((Promise[Nothing, Unit], Boolean), Promise[Nothing, Unit])],
                            initR: Ref[Boolean],
                            doneR: Ref[Boolean])


  def `π-enable`(enabled: `Π-Set`[String])
                (using % : %): UIO[Unit] =
    %.update(enabled.foldLeft(_) { (m, key) =>
                                    val n = if m.contains(key)
                                            then m(key).asInstanceOf[Int]
                                            else 0
                                    m + (key -> (n + 1))
                                 }
    )

  private def enable(key: String)
                    (using %)
                    (implicit `π-wand`: (`Π-Map`[String, `Π-Set`[String]], `Π-Map`[String, `Π-Set`[String]])): UIO[Unit] =
    val (_, spell) = `π-wand`
    `π-enable`(spell(key))


  private def unblock(map: Map[String, Int | (Boolean, +)], key: String)
                     (implicit ^ : String): UIO[Unit] =
    ZIO.when(map.contains(^ + key))(map(^ + key).asInstanceOf[(Boolean, +)]._2._1._1._1.succeed(None)).unit

  private def `π-discard`(map: Map[String, Int | (Boolean, +)], discarded: `Π-Set`[String])
                         (implicit ^ : String): UIO[Set[String]] =
    ZIO.collectAllParDiscard(discarded.toList.map(unblock(map, _))).as(discarded.map(^ + _))

  private def discard(key: String, map: Map[String, Int | (Boolean, +)])
                     (using String)
                     (implicit `π-wand`: (`Π-Map`[String, `Π-Set`[String]], `Π-Map`[String, `Π-Set`[String]])): UIO[Set[String]] =
    val (trick, _) = `π-wand`
    if trick.contains(key)
    then
      `π-discard`(map, trick(key))
    else
      ZIO.succeed(Set.empty)


  def peek(_plugins: Set[String])
          (using % : %, ** : **)
          (implicit `π-wand`: (`Π-Map`[String, `Π-Set`[String]], `Π-Map`[String, `Π-Set`[String]])): UIO[Unit] =
    %.modifyZIO { m =>
      val it =
        if m.exists(_._2.isInstanceOf[Int])
        then Map.empty
        else m
             .filter(_._2.asInstanceOf[(Boolean, +)]._1)
             .map(_ -> _.asInstanceOf[(Boolean, +)]._2._2)
             .toMap
      if it.isEmpty
      then
        ZIO.succeed(() -> m)
      else
        ∥(it)(`π-wand`._1)().map {
          case (key1, key2, ein, delay) =>
            val (pcko1, _) = m(key1).asInstanceOf[(Boolean, +)]._2
            val (pcko2, _) = m(key2).asInstanceOf[(Boolean, +)]._2
            (key1, key2) -> (delay, ein, (pcko1, pcko2))
        } match
          case Nil =>
            ZIO.succeed(() -> m)
          case nel =>
            ZIO.collectAll {
              nel.map {
                case ((key1, key2), (_, _, (((p1, c1), _), ((p2, c2), _)))) =>
                  val k1 = key1.substring(36)
                  val k2 = key2.substring(36)
                  val  ^ = key1.substring(0, 36)
                  val ^^ = key2.substring(0, 36)
                  for
                    s1 <- p1.isDone.negate.flatMap { if _ then discard(k1, m)(using  ^) else ZIO.succeed(Set.empty) }
                    s2 <- if k1 == k2
                          then ZIO.succeed(Set.empty)
                          else p2.isDone.negate.flatMap { if _ then discard(k2, m)(using ^^) else ZIO.succeed(Set.empty) }
                  yield
                    (s1 ++ s2 ++ when(c1 eq null)(key1) ++ when(c2 eq null)(key2))
                 -> (Nil ++ unless(c1 eq null)(key1) ++ unless(k1 == k2)(unless(c2 eq null)(key2)).flatten)
              }
            }.map(_.foldRight(m) {
                    case ((ks, ls), map) =>
                      ls.map { key => key -> (false, map(key).asInstanceOf[(Boolean, +)]._2) }
                        .foldLeft(ks.foldLeft(map)(_ - _))(_ + _)
                  }
            ).flatMap(mʹ => **.offer(nel).unit.map(_ -> mʹ))
    }


  private def canExit(using % : %)
                     (implicit `π-wand`: (`Π-Map`[String, `Π-Set`[String]], `Π-Map`[String, `Π-Set`[String]])): UIO[Boolean] =
    def exit(m: Map[String, Int | (Boolean, +)]): Boolean =
      val (trick, _) = `π-wand`
      !m.exists(_._2.isInstanceOf[Int])
      && m.forall {
           case (_, (true, (_, (_, None, _)))) => false
           case (key1, (true, (_, (e1, Some(p1), _)))) =>
             val ^ = key1.substring(0, 36)
             !m.exists {
               case (key2, (true, (_, (e2, Some(p2), _)))) if (e1 eq e2) && p1.isLeft == p2.isRight =>
                 val ^^ = key2.substring(0, 36)
                 ^ != ^^
                 || {
                   val k1 = key1.substring(36)
                   val k2 = key2.substring(36)
                   !trick.contains(k1) || !trick(k1).contains(k2)
                 }
               case _ => false
             }
           case _ => true
         }
    %.modify { m => exit(m) -> m }

  private def doExit(using % : %): UIO[Unit] =
    %.get.flatMap { m =>
      val ks = m.filterNot(_._2.isInstanceOf[Int]).keys.toList
      ZIO.collectAllParDiscard(ks.map(m(_).asInstanceOf[(Boolean, +)]._2._1._1._1.succeed(None))) *>
      ZIO.collectAllParDiscard(ks.map(m(_).asInstanceOf[(Boolean, +)]._2._1._1._2 match { case null => ZIO.unit
                                                                                          case it => it.get.flatMap(_.succeed(None).unit) }))
    }


  def loopʹ(parameters: `Π-Parameters`, started: Ref[Long], batch: Ref[Long], restore: ZIO.InterruptibilityRestorer, feedback: Feedback)
           (using % : %, ! : !, &| : &|, - : -, * : *, ** : **, ^ : ^)
           (using `}{`.`][`, TSemaphore)
           (implicit `π-wand`: (`Π-Map`[String, `Π-Set`[String]], `Π-Map`[String, `Π-Set`[String]])): UIO[Unit] =
    for
      _ <- batch.set(0L) *> restore(*.acquire.onExit { case Exit.Success(_) => batch.update(_ + 1) case _ => ZIO.unit }.repeatN(parameters.threshold-1)).timeout(parameters.timeout.microseconds).exit
      m  =
        for
          nel <- **.poll.map(_.getOrElse(Nil))
          stp <-
            if nel.isEmpty
            then
              (started.get <*> batch.get).map(_ + _).flatMap {
                case 0L =>
                  canExit.flatMap(if _ then doExit *> ZIO.succeed(None) else ZIO.succeed(Some(false)))
                case _  =>
                  feedback.pauseRP_stopR_exitRP.get.map(_._1._2).flatMap(if _ then doExit *> ZIO.succeed(Some(true)) else ZIO.succeed(Some(false)))
              }
            else
              (feedback.pauseRP_stopR_exitRP.get.map(_._1._2) <*> Semaphore[UIO](parameters.parallelism)).flatMap { (stop, sem) =>
                val fun = { (f: (((String, String), ++++)) => UIO[Unit]) => if parameters.parallelism == 1 then ZIO.collectAllDiscard(nel.map(f)) else ZIO.collectAllParDiscard(nel.map(f)) }
                fun { case ((key1, key2), (delay, (eth, in), (((p1, c1), (key, ord)), ((p2, c2), (keyʹ, ordʹ))))) =>
                        val k1 = key1.substring(36)
                        val k2 = key2.substring(36)
                        if stop
                        then
                          for
                            _ <- p1.succeed(None)
                            _ <- p2.succeed(None).unless(k1 == k2)
                            _ <- ZIO.unless(c1 eq null)(c1.get.flatMap(_.succeed(None)))
                            _ <- ZIO.unless(c2 eq null)(c2.get.flatMap(_.succeed(None))).unless(k1 == k2)
                          yield
                            ()
                        else
                          for
                            cb <- CyclicBarrier.make(if k1 == k2 then 2 else 3)
                            _  <- sem.acquire
                            _  <- eth.fold(ZIO.unit)(_.acquire)
                            _  <- started.update(_ + 1)
                            fb <- ( for
                                      _ <- ZIO.unless(k1 == k2) {
                                             (ord, ordʹ) match
                                               case (dir: `π-$`, dirʹ: `π-$`) =>
                                                 `}{`.><.π(key, dir, keyʹ, dirʹ)
                                               case (cap: `π-ζ`, capʹ: `π-ζ`) =>
                                                 `}{`.><.ζ(key, cap, keyʹ, capʹ)
                                           }
                                      _ <- cb.await.exit
                                      _ <- enable(k1)
                                      _ <- enable(k2).unless(k1 == k2)
                                      _ <- eth.fold(ZIO.unit)(_.release)
                                      _ <- sem.release
                                      _ <- started.update(_ - 1)
                                    yield
                                      ()
                                  ).fork
                            _  <- p1.succeed(Some((delay, cb, fb, in)))
                            _  <- p2.succeed(Some((delay, cb, fb, in))).unless(k1 == k2)
                            _  <- ZIO.unless(c1 eq null)(c1.get.flatMap(_.succeed(Some((delay, cb, fb, in)))))
                            _  <- ZIO.unless(c2 eq null)(c2.get.flatMap(_.succeed(Some((delay, cb, fb, in))))).unless(k1 == k2)
                          yield
                            ()
                      }
              } *> ZIO.succeed(Some(false))
        yield
          stp
      s <- ^.withPermit(*.available.flatMap(*.acquireN) *> peek(parameters.plugins) *> m)
      _ <- s.fold(ZIO.unit)(if _ then stopʹ(parameters, restore)
                            else ZIO.yieldNow *> loopʹ(parameters, started, batch, restore, feedback))
    yield
      ()

  private def stopʹ(parameters: `Π-Parameters`, restore: ZIO.InterruptibilityRestorer)
                   (using % : %, ! : !, * : *, ** : **, ^ : ^)
                   (implicit `π-wand`: (`Π-Map`[String, `Π-Set`[String]], `Π-Map`[String, `Π-Set`[String]])): UIO[Unit] =
    for
      _ <- restore(*.acquireN(parameters.threshold)).timeout(parameters.timeout.microseconds).exit
      m  =
        for
          nel  <- **.poll.map(_.getOrElse(Nil))
          _    <- ZIO.collectAllDiscard {
                    nel.map {
                      case ((key1, key2), (_, _, (((p1, c1), _), ((p2, c2), _)))) =>
                        val k1 = key1.substring(36)
                        val k2 = key2.substring(36)
                        for
                          _ <- p1.succeed(None)
                          _ <- p2.succeed(None).unless(k1 == k2)
                          _ <- ZIO.unless(c1 eq null)(c1.get.flatMap(_.succeed(None)))
                          _ <- ZIO.unless(c2 eq null)(c2.get.flatMap(_.succeed(None))).unless(k1 == k2)
                        yield
                          ()
                    }
                  }
        yield
          ()
      _ <- ^.withPermit(*.available.flatMap(*.acquireN) *> peek(parameters.plugins) *> m)
      _ <- ZIO.yieldNow *> stopʹ(parameters, restore).unlessZIO(!.isDone)
    yield
      ()

  def loop0(parameters: `Π-Parameters`, started: Ref[Long], restore: ZIO.InterruptibilityRestorer, feedback: Feedback)
           (using % : %, ! : !, &| : &|, - : -, * : *, ** : **)
           (using `}{`.`][`, TSemaphore)
           (implicit `π-wand`: (`Π-Map`[String, `Π-Set`[String]], `Π-Map`[String, `Π-Set`[String]])): UIO[Unit] =
    for
      nel  <- **.take
      opt  <- ( if nel.isEmpty
                then
                  (started.get <*> **.size.map(_.toLong)).map(_ + _).flatMap {
                    case 0L =>
                      restore(**.take).timeout(parameters.timeout.microseconds).exit.flatMap {
                        case Exit.Success(Some(nel))        =>
                          ZIO.succeed(Some(nel))
                        case Exit.Success(_)
                           | Exit.Failure(Cause.Interrupt(_, _)) =>
                          ZIO.succeed(None)
                        case Exit.Failure(cause)                 =>
                          ZIO.failCause(cause)
                      }
                    case _  =>
                      ZIO.succeed(Some(nel))
                  }
                else
                  ZIO.succeed(Some(nel))
              )
      stp  <- ( if opt eq None
                then
                  canExit.tap(if _ then doExit else ZIO.unit)
                else if opt.get.isEmpty
                then
                  feedback.pauseRP_stopR_exitRP.get.map(_._1._2).tap(if _ then doExit *> stop0 else ZIO.unit)
                else
                  val nel = opt.get
                  (feedback.pauseRP_stopR_exitRP.get.map(_._1._2) <*> Semaphore[UIO](parameters.parallelism)).flatMap { (stop, sem) =>
                    val fun = { (f: (((String, String), ++++)) => UIO[Unit]) => if parameters.parallelism == 1 then ZIO.collectAllDiscard(nel.map(f)) else ZIO.collectAllParDiscard(nel.map(f)) }
                    fun { case ((key1, key2), (delay, (eth, in), (((p1, c1), (key, ord)), ((p2, c2), (keyʹ, ordʹ))))) =>
                            val k1 = key1.substring(36)
                            val k2 = key2.substring(36)
                            if stop
                            then
                              for
                                _ <- **.offer(Nil)
                                _ <- p1.succeed(None)
                                _ <- p2.succeed(None).unless(k1 == k2)
                                _ <- ZIO.unless(c1 eq null)(c1.get.flatMap(_.succeed(None)))
                                _ <- ZIO.unless(c2 eq null)(c2.get.flatMap(_.succeed(None))).unless(k1 == k2)
                              yield
                                ()
                            else
                              for
                                cb <- CyclicBarrier.make(if k1 == k2 then 2 else 3)
                                _  <- sem.acquire
                                _  <- eth.fold(ZIO.unit)(_.acquire)
                                _  <- started.update(_ + 1)
                                fb <- ( for
                                          _ <- ZIO.unless(k1 == k2) {
                                                 (ord, ordʹ) match
                                                   case (dir: `π-$`, dirʹ: `π-$`) =>
                                                     `}{`.><.π(key, dir, keyʹ, dirʹ)
                                                   case (cap: `π-ζ`, capʹ: `π-ζ`) =>
                                                     `}{`.><.ζ(key, cap, keyʹ, capʹ)
                                               }
                                          _ <- cb.await.exit
                                          _ <- enable(k1)
                                          _ <- enable(k2).unless(k1 == k2)
                                          _ <- eth.fold(ZIO.unit)(_.release)
                                          _ <- sem.release
                                          _ <- started.updateAndGet(_ - 1).map(_ == 0).flatMap(**.offer(Nil).when(_))
                                        yield
                                          ()
                                      ).fork
                                _  <- p1.succeed(Some((delay, cb, fb, in)))
                                _  <- p2.succeed(Some((delay, cb, fb, in))).unless(k1 == k2)
                                _  <- ZIO.unless(c1 eq null)(c1.get.flatMap(_.succeed(Some((delay, cb, fb, in)))))
                                _  <- ZIO.unless(c2 eq null)(c2.get.flatMap(_.succeed(Some((delay, cb, fb, in))))).unless(k1 == k2)
                              yield
                                ()
                          }
                  } *> ZIO.succeed(false)
              )
      _    <- ZIO.yieldNow *> loop0(parameters, started, restore, feedback).unless(stp)
    yield
      ()

  private def stop0(using ! : !, ** : **): UIO[Unit] =
    for
      nel  <- **.take
      _    <- ZIO.collectAllDiscard {
                nel.map {
                  case ((key1, key2), (_, _, (((p1, c1), _), ((p2, c2), _)))) =>
                    val k1 = key1.substring(36)
                    val k2 = key2.substring(36)
                    for
                      _ <- p1.succeed(None)
                      _ <- p2.succeed(None).unless(k1 == k2)
                      _ <- ZIO.unless(c1 eq null)(c1.get.flatMap(_.succeed(None)))
                      _ <- ZIO.unless(c2 eq null)(c2.get.flatMap(_.succeed(None))).unless(k1 == k2)
                    yield
                      ()
                }
              }
      _    <- ZIO.yieldNow *> stop0.unlessZIO(!.isDone)
    yield
      ()

  def poll(using % : %, / : /, \ : \): UIO[Unit] =
    /.take.flatMap {
      case null => ZIO.unit
      case ((^ @ (_: String), key), it @ (((p, _), _), _)) =>
        p.isDone.negate.flatMap {
          if _
          then
            \(
              %.update { m =>
                         val n = m(key).asInstanceOf[Int] - 1
                         ( if n == 0
                           then
                             m - key
                           else
                             m + (key -> n)
                         ) + (^ + key -> (true, it))
              }
            )
          else
            %.update(_ + (^ + key -> (false, it)))
        } *> ZIO.yieldNow *> poll
    }
