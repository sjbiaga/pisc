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

package object sΠ:

  import _root_.scala.concurrent.duration.FiniteDuration

  import _root_.scala.collection.immutable.{ Map, Set }

  import _root_.scala.reflect.{ ClassTag, classTag }

  import _root_.cats.syntax.applicative.*
  import _root_.cats.syntax.flatMap.*
  import _root_.cats.syntax.functor.*

  import _root_.cats.{ Applicative, Defer, Functor, Monad }
  import _root_.cats.data.OptionT
  import _root_.cats.effect.{ Deferred, Ref, Temporal }
  import _root_.cats.effect.std.{ Semaphore, UUIDGen }

  import _root_.io.github.timwspence.cats.stm.STM

  import `Π-loop`.{ <>, %, /, \ }
  import `Π-stats`.Rate

  import `π-$`.*, `π-ζ`.*


  type `Π-Map`[K, +V] = Map[K, V]

  type `Π-Set`[A] = Set[A]

  type `Π-Function0`[F[_]] = () => String ?=> OptionT[F, Unit]
  type `Π-Function1`[F[_]] = `()`[F] => String ?=> OptionT[F, Unit]

  /**
    * Type of ether.
    */
  type `{}`[F[_]] = Option[Semaphore[F]]

  /**
    * Type of causal sets.
    */
  type `[]` = Set[Long]


  /**
    * Type for [[cats.effect.IOLocal]], [[zio.FiberRef]], etc.
    */
  open case class `Π-FiberLocal`[F[_], A](get: F[A], set: A => F[Unit])


  /**
    * Wraps ambient keys.
    *
    * @param value
    */
  final class `)(`(private val value: Any) extends AnyVal:
    override def toString: String = value.toString

  object `)(`:
    /**
      * Initial ambient unique key.
      */
    def apply[F[_]: Functor: UUIDGen](): F[`)(`] =
      UUIDGen.randomUUID[F].map(new `)(`(_))

  /**
    * Type of keys in [[`][`]].
    */
  type `)*(` = Set[`)(`]


  sealed abstract trait Ordʹ { val ord: Int }
  sealed trait Ord(val ord: Int) extends Ordʹ

  val `π-τ` = new Ord(-1) {}

  /**
    * Type of directions.
    */
  enum `π-$` extends Ordʹ {
    case `π-local` extends `π-$` with Ord(0)
    case `π-s2s`   extends `π-$` with Ord(1)
    case `π-p2c`   extends `π-$` with Ord(2)
    case `π-c2p`   extends `π-$` with Ord(2)
  }

  /**
    * Type of capabilities.
    */
  enum `π-ζ` extends Ordʹ {
    case `π-enter`  extends `π-ζ` with Ord(3)
    case `π-accept` extends `π-ζ` with Ord(3)
    case `π-exit`   extends `π-ζ` with Ord(4)
    case `π-expel`  extends `π-ζ` with Ord(4)
    case `π-merge+` extends `π-ζ` with Ord(5)
    case `π-merge-` extends `π-ζ` with Ord(5)
  }


  extension [F[_]: Functor, A](self: OptionT[F, Option[A]])
    def semiflatten: OptionT[F, A] =
      OptionT(self.value.map(_.flatten))

  extension (_self: OptionT.type)
    def sleep[F[_]: Temporal](time: FiniteDuration): OptionT[F, Unit] =
      Temporal[[X] =>> OptionT[F, X]].sleep(time)
    def unit[F[_]: Monad]: OptionT[F, Unit] =
      Monad[[X] =>> OptionT[F, X]].unit


  inline def `π-exclude`[F[_]](enabled: String*)
                              (using % : %[F], \ : \[F]): F[Unit] =
    \(`π-exclude`(Set.from(enabled)))

  private def `π-exclude`[F[_]](enabled: `Π-Set`[String])
                               (using % : %[F]): F[Unit] =
    %.update(enabled.foldLeft(_) { (m, key) =>
                                   val n = m(key).asInstanceOf[Int] - 1
                                   if n == 0
                                   then
                                     m - key
                                   else
                                     m + (key -> n)
                                 }
    )

  private def exclude[F[_]: Applicative](key: String)
                           (using %[F])
                           (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]]): F[Unit] =
    `π-exclude`(`π-elvis`(key)).whenA(`π-elvis`.contains(key))


  /**
    * restriction aka new name
    */
  final class ν[F[_]: Defer: Temporal: UUIDGen]:

    def map[B](f: `()`[F] => B): OptionT[F, B] = flatMap(f andThen OptionT.pure[F].apply)
    def flatMap[B](f: `()`[F] => OptionT[F, B]): OptionT[F, B] =
      OptionT.liftF(
        for
          loc <- Semaphore[F](1)
          s2s <- Semaphore[F](1)
          p2c <- Semaphore[F](1)
          acc <- Semaphore[F](1)
          exp <- Semaphore[F](1)
          mrg <- Semaphore[F](1)
        yield
          Map(
            `π-local`.ord  -> Some(loc),
            `π-s2s`.ord    -> Some(s2s),
            `π-p2c`.ord    -> Some(p2c),
            `π-accept`.ord -> Some(acc),
            `π-expel`.ord  -> Some(exp),
            `π-merge+`.ord -> Some(mrg)
          )
      ).flatMap(f(_))


  /**
    * silent transition
    */
  final class τ[F[_]: Temporal: UUIDGen] extends τMacros[F]:

    def apply(rate: Rate)(key: String, `)(`: `Π-FiberLocal`[F, `)(`])
             (using % : %[F], / : /[F])
             (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                       ^ : String, `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      for
        _        <- OptionT.liftF(exclude(key))
        deferred <- OptionT.liftF(Deferred[F, Option[<>[F]]])
        `)(`     <- OptionT.liftF(`)(`.get)
        `][`     <- OptionT.liftF(`[]`.get)
        timestamp <- OptionT.liftF(Temporal[F].realTime.map(_.toMillis) >>= Ref[F].of[Long])
        _        <- OptionT.liftF(/.offer(^ -> key -> ((deferred -> null, `)(` -> `π-τ`, timestamp), (`None {}`, None, rate, `][`))))
        tuple    <- OptionT.liftF(deferred.get).semiflatten
        (b, f,
         _, s)    = tuple
        _        <- OptionT.liftF(b.await)
        _        <- OptionT.liftF(f.join)
        _        <- OptionT.liftF(`[]`.set(s))
      yield
        ()

    /**
      * modulo replication guard
      */
    def apply(_f: false)(parallelism: Int, rate: Rate)(key: String, `)(`: `Π-FiberLocal`[F, `)(`])(body: `Π-Function0`[F])
                        (using %[F], /[F], \[F])
                        (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      super.silent(false)(parallelism, rate)(key, `)(`)(body)

    /**
      * modulo replication guard w/ pace
      */
    def apply(_f: false)(pace: FiniteDuration, parallelism: Int, rate: Rate)(key: String, `)(`: `Π-FiberLocal`[F, `)(`])(body: `Π-Function0`[F])
                        (using %[F], /[F], \[F])
                        (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      super.silent(false)(pace, parallelism, rate)(key, `)(`)(body)

    /**
      * modulo replication guard w/ code
      */
    def apply(_t: true)(parallelism: Int, rate: Rate)(key: String, `)(`: `Π-FiberLocal`[F, `)(`])(code: => OptionT[F, Any])(body: `Π-Function0`[F])
                       (using %[F], /[F], \[F])
                       (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      super.silent(true)(parallelism, rate)(key, `)(`)(code)(body)

    /**
      * modulo replication guard w/ pace w/ code
      */
    def apply(_t: true)(pace: FiniteDuration, parallelism: Int, rate: Rate)(key: String, `)(`: `Π-FiberLocal`[F, `)(`])(code: => OptionT[F, Any])(body: `Π-Function0`[F])
                       (using %[F], /[F], \[F])
                       (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      super.silent(true)(pace, parallelism, rate)(key, `)(`)(code)(body)


  /**
    * names and values
    */
  final implicit class `()`[F[_]: Defer: Temporal: UUIDGen](val name: Any) extends Macros[F]:

    protected def map = `()`[Map[Int, `{}`[F]]]

    def ====(that: `()`[F]) =
      try
        this.map eq that.map
      catch _ =>
        this.name == that.name

    inline def `()`[T]: T = name.asInstanceOf[T]
    inline def `()`(using DummyImplicit): `()`[F] = this

    // MODULO REPLICATION ///////////////////////////////////////////////// π //

    /////////////////////////////////////////////////////////////////// BOUND //

    /**
      * modulo replication bound output guard
      */
    def apply(_nu: "ν")(_f: false)(parallelism: Int, rate: Rate)(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(body: `Π-Function1`[F])
                                  (using %[F], /[F], \[F])
                                  (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      super.output("ν")(false)(parallelism, rate)(key, `)(`, dir)(body)

    /**
      * modulo replication bound output guard w/ pace
      */
    def apply(_nu: "ν")(_f: false)(pace: FiniteDuration, parallelism: Int, rate: Rate)(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(body: `Π-Function1`[F])
                                  (using %[F], /[F], \[F])
                                  (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      super.output("ν")(false)(pace, parallelism, rate)(key, `)(`, dir)(body)

    /**
      * modulo replication bound output guard w/ code
      */
    def apply(_nu: "ν")(_t: true)(parallelism: Int, rate: Rate)(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(code: => OptionT[F, Any])(body: `Π-Function1`[F])
                                 (using %[F], /[F], \[F])
                                 (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      super.output("ν")(true)(parallelism, rate)(key, `)(`, dir)(code)(body)

    /**
      * modulo replication bound output guard w/ pace w/ code
      */
    def apply(_nu: "ν")(_t: true)(pace: FiniteDuration, parallelism: Int, rate: Rate)(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(code: => OptionT[F, Any])(body: `Π-Function1`[F])
                                 (using %[F], /[F], \[F])
                                 (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      super.output("ν")(true)(pace, parallelism, rate)(key, `)(`, dir)(code)(body)

    //////////////////////////////////////////////////////////////// CONSTANT //

    /**
      * modulo constant replication output guard
      */
    def apply(_f: false)(parallelism: Int, rate: Rate, value: `()`[F])(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(body: `Π-Function0`[F])
                        (using %[F], /[F], \[F])
                        (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      super.output(false)(parallelism, rate, value)(key, `)(`, dir)(body)

    /**
      * modulo constant replication output guard w/ pace
      */
    def apply(_f: false)(pace: FiniteDuration, parallelism: Int, rate: Rate, value: `()`[F])(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(body: `Π-Function0`[F])
                        (using %[F], /[F], \[F])
                        (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      super.output(false)(pace, parallelism, rate, value)(key, `)(`, dir)(body)

    /**
      * modulo constant replication output guard w/ code
      */
    def apply(_t: true)(parallelism: Int, rate: Rate, value: `()`[F])(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(code: => OptionT[F, Any])(body: `Π-Function0`[F])
                       (using %[F], /[F], \[F])
                       (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      super.output(true)(parallelism, rate, value)(key, `)(`, dir)(code)(body)

    /**
      * modulo constant replication output guard w/ pace w/ code
      */
    def apply(_t: true)(pace: FiniteDuration, parallelism: Int, rate: Rate, value: `()`[F])(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(code: => OptionT[F, Any])(body: `Π-Function0`[F])
                       (using %[F], /[F], \[F])
                       (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      super.output(true)(pace, parallelism, rate, value)(key, `)(`, dir)(code)(body)

    //////////////////////////////////////////////////////////////// VARIABLE //

    /**
      * modulo variable replication output guard
      */
    def apply[S: ClassTag](_s: "*")(_f: false)(parallelism: Int, rate: Rate, value: => S)(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(body: `Π-Function0`[F])(using DummyImplicit)
                                              (using %[F], /[F], \[F])
                                              (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      if classTag[S].runtimeClass eq getClass
      then
        apply(false)(parallelism, rate, value.asInstanceOf[`()`[F]])(key, `)(`, dir)(body)
      else
        Defer[[X] =>> OptionT[F, X]].defer(apply("*")(false)(parallelism, rate, OptionT.pure(value))(key, `)(`, dir)(body))

    /**
      * modulo variable replication output guard w/ pace
      */
    def apply[S: ClassTag](_s: "*")(_f: false)(pace: FiniteDuration, parallelism: Int, rate: Rate, value: => S)(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(body: `Π-Function0`[F])(using DummyImplicit)
                                              (using %[F], /[F], \[F])
                                              (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      if classTag[S].runtimeClass eq getClass
      then
        apply(false)(pace, parallelism, rate, value.asInstanceOf[`()`[F]])(key, `)(`, dir)(body)
      else
        Defer[[X] =>> OptionT[F, X]].defer(apply("*")(false)(pace, parallelism, rate, OptionT.pure(value))(key, `)(`, dir)(body))

    /**
      * modulo variable replication output guard w/ code
      */
    def apply[S: ClassTag](_s: "*")(_t: true)(parallelism: Int, rate: Rate, value: => S)(key: String, `)(`: `Π-FiberLocal`[F, `)(`])(code: => OptionT[F, Any])(dir: `π-$`)(body: `Π-Function0`[F])(using DummyImplicit)
                                             (using %[F], /[F], \[F])
                                             (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      if classTag[S].runtimeClass eq getClass
      then
        apply(true)(parallelism, rate, value.asInstanceOf[`()`[F]])(key, `)(`, dir)(code)(body)
      else
        Defer[[X] =>> OptionT[F, X]].defer(apply("*")(true)(parallelism, rate, OptionT.pure(value))(key, `)(`, dir)(code)(body))

    /**
      * modulo variable replication output guard w/ pace w/ code
      */
    def apply[S: ClassTag](_s: "*")(_t: true)(pace: FiniteDuration, parallelism: Int, rate: Rate, value: => S)(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(code: => OptionT[F, Any])(body: `Π-Function0`[F])(using DummyImplicit)
                                             (using %[F], /[F], \[F])
                                             (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      if classTag[S].runtimeClass eq getClass
      then
        apply(true)(pace, parallelism, rate, value.asInstanceOf[`()`[F]])(key, `)(`, dir)(code)(body)
      else
        Defer[[X] =>> OptionT[F, X]].defer(apply("*")(true)(pace, parallelism, rate, OptionT.pure(value))(key, `)(`, dir)(code)(body))

    /**
      * modulo variable replication output guard
      */
    def apply[S: ClassTag](_s: "*")(_f: false)(parallelism: Int, rate: Rate, value: => OptionT[F, S])(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(body: `Π-Function0`[F])
                                              (using %[F], /[F], \[F])
                                              (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      if classTag[S].runtimeClass eq getClass
      then
        Defer[[X] =>> OptionT[F, X]].defer(value.asInstanceOf[OptionT[F, `()`[F]]].flatMap(apply(false)(parallelism, rate, _)(key, `)(`, dir)(body)))
      else
        super.output("*")(false)(parallelism, rate, value)(key, `)(`, dir)(body)

    /**
      * modulo variable replication output guard w/ pace
      */
    def apply[S: ClassTag](_s: "*")(_f: false)(pace: FiniteDuration, parallelism: Int, rate: Rate, value: => OptionT[F, S])(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(body: `Π-Function0`[F])
                                              (using %[F], /[F], \[F])
                                              (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      if classTag[S].runtimeClass eq getClass
      then
        Defer[[X] =>> OptionT[F, X]].defer(value.asInstanceOf[OptionT[F, `()`[F]]].flatMap(apply(false)(pace, parallelism, rate, _)(key, `)(`, dir)(body)))
      else
        super.output("*")(false)(pace, parallelism, rate, value)(key, `)(`, dir)(body)

    /**
      * modulo variable replication output guard w/ code
      */
    def apply[S: ClassTag](_s: "*")(_t: true)(parallelism: Int, rate: Rate, value: => OptionT[F, S])(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(code: => OptionT[F, Any])(body: `Π-Function0`[F])
                                             (using %[F], /[F], \[F])
                                             (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      if classTag[S].runtimeClass eq getClass
      then
        Defer[[X] =>> OptionT[F, X]].defer(value.asInstanceOf[OptionT[F, `()`[F]]].flatMap(apply(true)(parallelism, rate, _)(key, `)(`, dir)(code)(body)))
      else
        super.output("*")(true)(parallelism, rate, value)(key, `)(`, dir)(code)(body)

    /**
      * modulo variable replication output guard w/ pace w/ code
      */
    def apply[S: ClassTag](_s: "*")(_t: true)(pace: FiniteDuration, parallelism: Int, rate: Rate, value: => OptionT[F, S])(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(code: => OptionT[F, Any])(body: `Π-Function0`[F])
                                             (using %[F], /[F], \[F])
                                             (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      if classTag[S].runtimeClass eq getClass
      then
        Defer[[X] =>> OptionT[F, X]].defer(value.asInstanceOf[OptionT[F, `()`[F]]].flatMap(apply(true)(pace, parallelism, rate, _)(key, `)(`, dir)(code)(body)))
      else
        super.output("*")(true)(pace, parallelism, rate, value)(key, `)(`, dir)(code)(body)

    /////////////////////////////////////////////////////////////////// INPUT //

    /**
      * modulo replication input guard
      */
    def apply(_n: Null)(_f: false)(parallelism: Int, rate: Rate)(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(body: `Π-Function1`[F])
                                  (using %[F], /[F], \[F])
                                  (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      super.input(false)(parallelism, rate)(key, `)(`, dir)(body)

    /**
      * modulo replication input guard w/ pace
      */
    def apply(_n: Null)(_f: false)(pace: FiniteDuration, parallelism: Int, rate: Rate)(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(body: `Π-Function1`[F])
                                  (using %[F], /[F], \[F])
                                  (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      super.input(false)(pace, parallelism, rate)(key, `)(`, dir)(body)

    /**
      * modulo replication input guard w/ code
      */
    def apply[T: ClassTag](_n: Null)(_t: true)(parallelism: Int, rate: Rate)(key: String, `)(`: `Π-FiberLocal`[F, `)(`])(code: T => OptionT[F, Any])(dir: `π-$`)(body: `Π-Function1`[F])
                                              (using %[F], /[F], \[F])
                                              (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      super.input(true)(parallelism, rate)(key, `)(`, dir)(code)(body)

    /**
      * modulo replication input guard w/ pace w/ code
      */
    def apply[T: ClassTag](_n: Null)(_t: true)(pace: FiniteDuration, parallelism: Int, rate: Rate)(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(code: T => OptionT[F, Any])(body: `Π-Function1`[F])
                                              (using %[F], /[F], \[F])
                                              (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      super.input(true)(pace, parallelism, rate)(key, `)(`, dir)(code)(body)

    // π ///////////////////////////////////////////////// modulo replication //

    /**
      * variable negative prefix i.e. variable output
      */
    def apply[S: ClassTag](_f: false)(rate: Rate, value: => S)(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)
                                     (using DummyImplicit)
                                     (using %[F], /[F])
                                     (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      if classTag[S].runtimeClass eq getClass
      then
        apply(rate, value.asInstanceOf[`()`[F]])(key, `)(`, dir)
      else
        Defer[[X] =>> OptionT[F, X]].defer(apply(false)(rate, OptionT.pure(value))(key, `)(`, dir))

    /**
      * variable negative prefix i.e. variable output
      */
    def apply[S: ClassTag](_t: true)(rate: Rate, value: => S)(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(code: => OptionT[F, Any])
                                    (using DummyImplicit)
                                    (using %[F], /[F])
                                    (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      if classTag[S].runtimeClass eq getClass
      then
        apply(rate, value.asInstanceOf[`()`[F]])(key, `)(`, dir)(code)
      else
        Defer[[X] =>> OptionT[F, X]].defer(apply(true)(rate, OptionT.pure(value))(key, `)(`, dir)(code))

    /**
      * variable negative prefix i.e. variable output
      */
    def apply[S: ClassTag](_f: false)(rate: Rate, value: => OptionT[F, S])(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)
                                     (using %[F], /[F])
                                     (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      if classTag[S].runtimeClass eq getClass
      then
        Defer[[X] =>> OptionT[F, X]].defer(value.asInstanceOf[OptionT[F, `()`[F]]].flatMap(apply(rate, _)(key, `)(`, dir)))
      else
        Defer[[X] =>> OptionT[F, X]].defer(value.map(new `()`(_)).flatMap(apply(rate, _)(key, `)(`, dir)))

    /**
      * variable negative prefix i.e. variable output
      */
    def apply[S: ClassTag](_t: true)(rate: Rate, value: => OptionT[F, S])(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(code: => OptionT[F, Any])
                                    (using %[F], /[F])
                                    (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      if classTag[S].runtimeClass eq getClass
      then
        Defer[[X] =>> OptionT[F, X]].defer(value.asInstanceOf[OptionT[F, `()`[F]]].flatMap(apply(rate, _)(key, `)(`, dir)(code)))
      else
        Defer[[X] =>> OptionT[F, X]].defer(value.map(new `()`(_)).flatMap(apply(rate, _)(key, `)(`, dir)(code)))

    /**
      * negative prefix i.e. output
      */
    def apply(rate: Rate, value: `()`[F])(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)
             (using % : %[F], / : /[F])
             (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                       ^ : String, `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      for
        _        <- OptionT.liftF(exclude(key))
        deferred <- OptionT.liftF(Deferred[F, Option[<>[F]]])
        `)(`     <- OptionT.liftF(`)(`.get)
        `][`     <- OptionT.liftF(`[]`.get)
        timestamp <- OptionT.liftF(Temporal[F].realTime.map(_.toMillis) >>= Ref[F].of[Long])
        _        <- OptionT.liftF(/.offer(^ -> key -> ((deferred -> null, `)(` -> dir, timestamp), (map(dir.ord), Some(Left(())), rate, `][`))))
        tuple    <- OptionT.liftF(deferred.get).semiflatten
        (b, f,
         i, s)    = tuple
        _        <- OptionT.liftF(i.set(value))
        _        <- OptionT.liftF(b.await)
        _        <- OptionT.liftF(f.join)
        _        <- OptionT.liftF(`[]`.set(s))
      yield
        ()

    /**
      * negative prefix i.e. output w/ code
      */
    def apply(rate: Rate, value: `()`[F])(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(code: => OptionT[F, Any])
             (using %[F], /[F])
             (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      apply(rate, value)(key, `)(`, dir).flatTap(_ => code)

    /**
      * positive prefix i.e. input
      */
    def apply(rate: Rate)(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)
             (using % : %[F], / : /[F])
             (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                       ^ : String, `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, `()`[F]] =
      for
        _        <- OptionT.liftF(exclude(key))
        deferred <- OptionT.liftF(Deferred[F, Option[<>[F]]])
        `)(`     <- OptionT.liftF(`)(`.get)
        result   <- OptionT.liftF(Ref[F].of[`()`[F]](null))
        `][`     <- OptionT.liftF(`[]`.get)
        timestamp <- OptionT.liftF(Temporal[F].realTime.map(_.toMillis) >>= Ref[F].of[Long])
        _        <- OptionT.liftF(/.offer(^ -> key -> ((deferred -> null, `)(` -> dir, timestamp), (map(dir.ord), Some(Right(result)), rate, `][`))))
        tuple    <- OptionT.liftF(deferred.get).semiflatten
        (b, f,
         _, s)    = tuple
        _        <- OptionT.liftF(b.await)
        _        <- OptionT.liftF(f.join)
        _        <- OptionT.liftF(`[]`.set(s))
        name     <- OptionT.liftF(result.get)
      yield
        name

    /**
      * positive prefix i.e. input w/ code
      */
    def apply[T: ClassTag](rate: Rate)(key: String, `)(`: `Π-FiberLocal`[F, `)(`], dir: `π-$`)(code: T => OptionT[F, Any])
                          (using %[F], /[F])
                          (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, `()`[F]] =
      apply(rate)(key, `)(`, dir)
        .map(_.name)
        .flatMap {
          case null  => OptionT.pure[F](null)
          case it: T => code(it)
        }.map(new `()`(_))

    // MODULO REPLICATION ///////////////////////////////////////////////// ζ //

    /**
      * modulo capability replication guard
      */
    def apply(_z: "ζ")(_f: false)(parallelism: Int, rate: Rate)(key: String, `)(`: `Π-FiberLocal`[F, `)(`], cap: `π-ζ`)(body: `Π-Function0`[F])
                                 (using %[F], /[F], \[F])
                                 (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      super.capability(false)(parallelism, rate)(key, `)(`, cap)(body)

    /**
      * modulo capability constant replication guard w/ pace
      */
    def apply(_z: "ζ")(_f: false)(pace: FiniteDuration, parallelism: Int, rate: Rate)(key: String, `)(`: `Π-FiberLocal`[F, `)(`], cap: `π-ζ`)(body: `Π-Function0`[F])
                                 (using %[F], /[F], \[F])
                                 (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      super.capability(false)(pace, parallelism, rate)(key, `)(`, cap)(body)

    /**
      * modulo capability replication guard w/ code
      */
    def apply(_z: "ζ")(_t: true)(parallelism: Int, rate: Rate)(key: String, `)(`: `Π-FiberLocal`[F, `)(`], cap: `π-ζ`)(code: => OptionT[F, Any])(body: `Π-Function0`[F])
                                (using %[F], /[F], \[F])
                                (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      super.capability(true)(parallelism, rate)(key, `)(`, cap)(code)(body)

    /**
      * modulo capability replication guard w/ pace w/ code
      */
    def apply(_z: "ζ")(_t: true)(pace: FiniteDuration, parallelism: Int, rate: Rate)(key: String, `)(`: `Π-FiberLocal`[F, `)(`], cap: `π-ζ`)(code: => OptionT[F, Any])(body: `Π-Function0`[F])
                                (using %[F], /[F], \[F])
                                (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      super.capability(true)(pace, parallelism, rate)(key, `)(`, cap)(code)(body)

    // ζ ///////////////////////////////////////////////// modulo replication //

    /**
      * capability prefix
      */
    def apply(rate: Rate)(key: String, `)(`: `Π-FiberLocal`[F, `)(`], cap: `π-ζ`)
             (using % : %[F], / : /[F])
             (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                       ^ : String, `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      for
        _        <- OptionT.liftF(exclude(key))
        deferred <- OptionT.liftF(Deferred[F, Option[<>[F]]])
        polarity  = cap == `π-enter` || cap == `π-exit` || cap == `π-merge+`
        `)(`     <- OptionT.liftF(`)(`.get)
        `][`     <- OptionT.liftF(`[]`.get)
        timestamp <- OptionT.liftF(Temporal[F].realTime.map(_.toMillis) >>= Ref[F].of[Long])
        _        <- OptionT.liftF(/.offer(^ -> key -> ((deferred -> null, `)(` -> cap, timestamp), (map(cap.ord), Some(if polarity then Right(null) else Left(())), rate, `][`))))
        tuple    <- OptionT.liftF(deferred.get).semiflatten
        (b, f,
         _, s)    = tuple
        _        <- OptionT.liftF(b.await)
        _        <- OptionT.liftF(f.join)
        _        <- OptionT.liftF(`[]`.set(s))
      yield
        ()

    /**
      * capability prefix w/ code
      */
    def apply(rate: Rate)(key: String, `)(`: `Π-FiberLocal`[F, `)(`], cap: `π-ζ`)(code: => OptionT[F, Any])
             (using %[F], /[F])
             (using `Π-Map`[String, `Π-Set`[String]], String, `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      apply(rate)(key, `)(`, cap).flatTap(_ => code)

    override def toString: String = if name == null then "null" else name.toString


  final class `}{`[F[_]: Monad: UUIDGen](val stm: STM[F]):

    import stm.*

    /**
      * Ambients' trees' nodes.
      */
    final case class `}{`(label: Option[String],
                          root: `)*(`,
                          children: Set[`)*(`],
                          siblings: Set[`)*(`])

    object `}{`:
      def apply(`)(`: `Π-FiberLocal`[F, `)(`], label: Option[String])
               (using `][`: `][`, `1`: TSemaphore): F[Unit] =
        for
          key  <- `)(`.get
          uuid <- sΠ.`)(`()
          node  = Set(uuid)
          _    <- `)(`.set(uuid)
          _    <- stm.commit {
            for
              _ <- `1`.acquire
              _ <- `][`.modify { m =>
                                 val root = m.keys.find(_.contains(key)).get
                                 val tree @ `}{`(_, _, children, _) = m(root)
                                 children.foldLeft {
                                   m + (node -> `}{`(label, root, Set.empty, children))
                                     + (root -> tree.copy(children = children + node))
                                 } { (m, child) =>
                                   val tree @ `}{`(_, _, _, siblings) = m(child)
                                   m + (child -> tree.copy(siblings = siblings + node))
                                 }
                               }
              _ <- `1`.release
            yield
              ()
          }
        yield
          ()

      /**
        * The label and the snapshot.
        */
      def apply(key: `)(`, snapshot: Boolean = false)
               (using `][`: `][`): Txn[(String, String)] =
        `][`.get.map { m =>
                       var root = m.keys.find(_.contains(key)).get
                       def label(node: `)*(`): String = m(node).label.getOrElse("")
                       label(root) -> (
                         if !snapshot
                         then ""
                         else
                           while m(root).root ne null do root = m(root).root
                           var id = 0
                           var tree = Map[`)*(`, Int](root -> id)
                           def make(root: `)*(`): Unit =
                             for
                               node <- m(root).children
                             do
                               id += 1
                               tree += node -> id
                               make(node)
                           make(root)
                           def xml(root: `)*(`, count: Int, indent: String): StringBuilder =
                             val pid = tree(root)
                             def siblings(node: `)*(`, count: Int): StringBuilder =
                               val sid = tree(node)
                               val sb = StringBuilder()
                               sb.append(raw"""$indent\t\t<siblings count='$count' sibling='$sid'>\n""")
                                 .append {
                                   ( for
                                       nodeʹ <- m(node).siblings
                                       sidʹ   = tree(nodeʹ)
                                     yield
                                       StringBuilder(raw"""$indent\t\t\t<node id='$sidʹ' label="${label(nodeʹ)}" parent='$pid' sibling='$sid'/>""")
                                   ).reduce(_.append("""\n""").append(_)).append("""\n""")
                                 }
                                 .append(raw"""$indent\t\t</siblings>\n""")
                             def children: StringBuilder =
                               val sb = StringBuilder()
                               sb.append(raw"""$indent<children count='$count' parent='$pid'>\n""")
                                 .append {
                                   ( for
                                       node <- m(root).children
                                       cid   = tree(node)
                                     yield
                                       val sbʹ = StringBuilder()
                                       val count = m(node).children.size
                                       if count == 0
                                       then
                                         val count = m(node).siblings.size
                                         if count == 0
                                         then
                                           sbʹ.append(raw"""$indent\t<node id='$cid' label="${label(node)}" parent='$pid'/>""")
                                         else
                                           sbʹ.append(raw"""$indent\t<node id='$cid' label="${label(node)}" parent='$pid'>\n""")
                                              .append(siblings(node, count))
                                              .append(raw"""$indent\t</node>""")
                                       else
                                         sbʹ.append(raw"""$indent\t<node id='$cid' label="${label(node)}" parent='$pid'>\n""")
                                            .append(xml(node, count, indent + """\t\t"""))
                                            .append("""\n""")
                                            .append {
                                              val count = m(node).siblings.size
                                              if count == 0
                                              then
                                                StringBuilder()
                                              else
                                                siblings(node, count)
                                            }
                                            .append(raw"""$indent\t</node>""")
                                   ).reduce(_.append("""\n""").append(_)).append("""\n""")
                                 }
                                 .append(raw"""$indent</children>""")
                             children
                           val count = m(root).children.size
                           val sb = StringBuilder()
                           if count == 0
                           then
                             sb.append(raw"""<root id='${tree(root)}' label="${label(root)}"/>\n""")
                               .toString
                           else
                             sb.append(raw"""<root id='${tree(root)}' label="${label(root)}">\n""")
                               .append(xml(root, count, """\t"""))
                               .append("""\n</root>""")
                               .toString
                       )
                     }

    /**
      * Type of ambients' trees.
      */
    type `][` = TVar[Map[`)*(`, `}{`]]

    object `][`:
      def apply(): F[(`)(`, `][`, TSemaphore)] =
        for
          uuid <- `)(`()
          root  = Set(uuid)
          map   = Map(root -> `}{`(None, null, Set.empty, Set.empty))
          tree <- stm.commit { TVar.of[Map[`)*(`, `}{`]](map) }
          sem  <- stm.commit { TSemaphore.make(1) }
        yield
          (uuid, tree, sem)

    object >< :

      @annotation.tailrec
      private def check(node: `)*(`,
                        nodeʹ: `)*(`,
                        dir_cap: `π-$` | `π-ζ`,
                        dir_capʹ: `π-$` | `π-ζ`)
                       (using `][`: `][`): Txn[Boolean] =
        (dir_cap, dir_capʹ) match
          case (`π-local`, `π-local`)   =>
            stm.pure(node == nodeʹ)
          case (`π-s2s`, `π-s2s`)
             | (`π-enter`, `π-accept`)
             | (`π-merge+`, `π-merge-`) =>
            `][`.get.map(_(node).siblings.contains(nodeʹ))
          case (`π-p2c`, `π-c2p`)
             | (`π-expel`, `π-exit`)    =>
            `][`.get.map(_(nodeʹ).root == node)
          case (`π-c2p`, `π-p2c`)       => check(nodeʹ, node, dir_capʹ, dir_cap)
          case (`π-accept`, `π-enter`)  => check(nodeʹ, node, dir_capʹ, dir_cap)
          case (`π-exit`, `π-expel`)    => check(nodeʹ, node, dir_capʹ, dir_cap)
          case (`π-merge-`, `π-merge+`) => check(nodeʹ, node, dir_capʹ, dir_cap)

      object π:

        def apply(key: `)(`, dir: `π-$`, keyʹ: `)(`, dirʹ: `π-$`)
                 (using `][`: `][`, `1`: TSemaphore): F[Unit] =
          stm.commit {
            for
              _     <- `1`.acquire
              node  <- `][`.get.map(_.keys.find(_.contains(key)).get)
              nodeʹ <- `][`.get.map(_.keys.find(_.contains(keyʹ)).get)
              _     <- check(node, nodeʹ, dir, dirʹ).flatMap(stm.check(_))
            yield
              ()
          }

      object ζ:

        private def remove(node: `)*(`, tree: `}{`)
                          (using `][`: `][`): Txn[Unit] =
          val `}{`(_, root, _, siblings) = tree
          `][`.modify { m =>
                        val rtree = m(root)
                        siblings.foldLeft {
                          m + (root -> rtree.copy(children = siblings))
                        } { (m, sibling) =>
                          val tree @ `}{`(_, _, _, siblings) = m(sibling)
                          m + (sibling -> tree.copy(siblings = siblings - node))
                        }
                      }

        private def insert(node: `)*(`, root: `)*(`)
                          (using `][`: `][`): Txn[Unit] =
          for
            _ <- `][`.modify { m =>
                               val tree = m(root)
                               tree.children.foldLeft(m) { (m, child) =>
                                 val tree @ `}{`(_, _, _, siblings) = m(child)
                                 m + (child -> tree.copy(siblings = siblings + node))
                               }
                             }
            _ <- `][`.modify { m =>
                               val ntree = m(node)
                               val rtree @ `}{`(_, _, children, _) = m(root)
                               m + (root -> rtree.copy(children = children + node))
                                 + (node -> ntree.copy(root = root, siblings = children))
                             }
          yield
            ()

        private def update(temp: `}{`, root: `)*(`, join: `)*(`)
                          (using `][`: `][`): Txn[Unit] =
          `][`.modify { m =>
                        val tree @ `}{`(_, _, children, _) = m(temp.root)
                        temp.siblings.foldLeft {
                          m + (temp.root -> tree.copy(children = children - root + join))
                        } { (m, sibling) =>
                          val tree @ `}{`(_, _, _, siblings) = m(sibling)
                          m + (sibling -> tree.copy(siblings = siblings - root + join))
                        }
                      }

        private def merge(tree: `}{`, join: `)*(`)
                         (using `][`: `][`): Txn[Unit] =
          for
            _ <- `][`.modify { tree.children.foldLeft(_) { (m, node) =>
                                val tree = m(node)
                                m + (node -> tree.copy(root = join))
                               }
                             }
            _ <- `][`.modify { m =>
                               val temp @ `}{`(_, _, children, _) = m(join)
                               tree.children.foldLeft {
                                 m + (join -> temp.copy(children = children ++ tree.children))
                               } { (m, node) =>
                                 val tree = m(node)
                                 m + (node -> tree.copy(siblings = tree.siblings ++ children))
                               }
                             }
          yield
            ()

        @annotation.tailrec
        private def apply(node: `)*(`, nodeʹ: `)*(`, cap: `π-ζ`, capʹ: `π-ζ`)
                         (using `][`: `][`): Txn[Unit] =
          cap match
            case `π-enter` | `π-exit` =>
              for
                m            <- `][`.get
                (root, tree)  = cap match
                                  case `π-enter` =>
                                    (nodeʹ, m(node))
                                  case `π-exit` =>
                                    (m(nodeʹ).root, m(node))
                _            <- remove(node, tree)
                _            <- insert(node, root)
              yield
                ()

            case `π-merge+` =>
              for
                m    <- `][`.get
                tree  = m(nodeʹ)
                _    <- remove(nodeʹ, tree)
                m    <- `][`.get
                temp  =  m(node)
                join  = node ++ nodeʹ
                _    <- `][`.modify { _ - node - nodeʹ + (join -> temp) }
                _    <- update(temp, node, join)
                _    <- merge(tree, join)
              yield
                ()

            case _ =>
              apply(nodeʹ, node, capʹ, cap)

        def apply(key: `)(`, cap: `π-ζ`, keyʹ: `)(`, capʹ: `π-ζ`)
                 (using `][`: `][`, `1`: TSemaphore): F[Unit] =
          stm.commit {
            for
              _     <- `1`.acquire
              node  <- `][`.get.map(_.keys.find(_.contains(key)).get)
              nodeʹ <- `][`.get.map(_.keys.find(_.contains(keyʹ)).get)
              _     <- check(node, nodeʹ, cap, capʹ).flatMap(stm.check(_))
              _     <- this(node, nodeʹ, cap, capʹ)
            yield
              ()
          }
