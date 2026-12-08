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

  import _root_.scala.collection.immutable.{ Map, Set }

  import _root_.scala.reflect.{ ClassTag, classTag }

  import _root_.cats.effect.std.Semaphore

  import _root_.cats.effect.std.Semaphore
  import _root_.zio.interop.catz.generic.*
  import _root_.zio.{ Duration, Exit, FiberRef, Promise, Random, Ref, Schedule, Task, UIO, ZIO }
  import _root_.zio.concurrent.CyclicBarrier
  import _root_.zio.stm.{ TRef, TSemaphore }
  import _root_.zio.stm.{ USTM, ZSTM }
  import _root_.zio.stream.ZStream

  import `Π-loop`.{ <>, +, %, /, \, currentTimeMillis }
  import `Π-stats`.Rate

  import `π-$`.*, `π-ζ`.*


  type `Π-Map`[K, +V] = Map[K, V]

  type `Π-Set`[A] = Set[A]

  type `Π-Function0` = () => String ?=> ZStream[Any, Nothing, Unit]
  type `Π-Function1` = `()` => String ?=> ZStream[Any, Nothing, Unit]

  /**
    * Type of ether.
    */
  type `{}` = Option[Semaphore[UIO]]

  /**
    * Type of causal sets.
    */
  type `[]` = Set[Long]


  given [A]: Conversion[Task[A], UIO[A]] =
    _.either.map {
      case Right(it) => it
      case _         => null.asInstanceOf[A]
    }


  private def exec[T](code: Task[T]): UIO[T] =
    code.fork.flatMap(_.join.exit).map {
      case Exit.Success(it) => it
      case _                => null.asInstanceOf[T]
    }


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
    def apply(): UIO[`)(`] =
      Random.nextUUID.map(new `)(`(_))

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


  inline def `π-exclude`(enabled: String*)
                        (using % : %, \ : \): UIO[Unit] =
    \(`π-exclude`(Set.from(enabled)))

  private def `π-exclude`(enabled: `Π-Set`[String])
                         (using % : %): UIO[Unit] =
    %.update(enabled.foldLeft(_) { (m, key) =>
                                   val n = m(key).asInstanceOf[Int] - 1
                                   if n == 0
                                   then
                                     m - key
                                   else
                                     m + (key -> n)
                                 }
    )

  private def exclude(key: String)
                     (using % : %)
                     (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]]): UIO[Unit] =
    ZIO.when(`π-elvis`.contains(key))(`π-exclude`(`π-elvis`(key))).unit


  /**
    * restriction aka new name
    */
  object ν:

    private[sΠ] def apply(): UIO[`()`] =
      for
        loc <- Semaphore[UIO](1)
        s2s <- Semaphore[UIO](1)
        p2c <- Semaphore[UIO](1)
        acc <- Semaphore[UIO](1)
        exp <- Semaphore[UIO](1)
        mrg <- Semaphore[UIO](1)
      yield
        Map(
          `π-local`.ord  -> Some(loc),
          `π-s2s`.ord    -> Some(s2s),
          `π-p2c`.ord    -> Some(p2c),
          `π-accept`.ord -> Some(acc),
          `π-expel`.ord  -> Some(exp),
          `π-merge+`.ord -> Some(mrg)
        )

    def map[B](f: `()` => B): ZStream[Any, Nothing, B] = flatMap(f andThen ZStream.succeed)
    def flatMap[B](f: `()` => ZStream[Any, Nothing, B]): ZStream[Any, Nothing, B] = ZStream.fromZIO(this()).flatMap(f)


  /**
    * silent transition
    */
  object τ:

    private val `None {}`: `{}` = None

    object `(!)`:

      object `(+)`:

        private def apply(rate: Rate)(key: String, `)(`: FiberRef[`)(`])(sleep: UIO[Unit])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                         (using % : %, / : /, \ : \)
                         (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                                   ^ : String, `[]`: FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          for
            discard  <- if ! then ZStream.fromZIO(exclude(key)) *> ZStream.succeed(false)
                        else ZStream.fromZIO(?.await)
            _        <- if discard then ZStream.fromZIO(-.await.exit) else ZStream.unit
            if !discard
            promise  <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]])
            continue <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]].flatMap(Ref.make))
            _        <- if ! then ZStream.unit
                        else ZStream.fromZIO(promise.succeed(None))
            enabled  <- ZStream.fromZIO(promise.isDone.negate.flatMap(Ref.make))
            `)(`     <- ZStream.fromZIO(`)(`.get)
            `][`     <- ZStream.fromZIO(`[]`.get)
            timestamp <- ZStream.fromZIO(currentTimeMillis.flatMap(Ref.make))
            _        <- ZStream.fromZIO(/.offer(^ -> key -> ((promise -> continue, `)(` -> `π-τ`, timestamp), (`None {}`, None, rate, `][`))))
            cb_fb_in <- ZStream.fromZIO(promise.await)
            discard  <- if ! then ZStream.fromZIO(?.succeed(cb_fb_in eq None) *> ?.await)
                        else ZStream.succeed(false)
            _        <- if discard then ZStream.fromZIO(-.await.exit) else ZStream.unit
            if !discard
            timeset   = currentTimeMillis.flatMap(timestamp.set)
            sr <- ZStream.fromZIO(Ref.make(false))
            _  <- ZStream.fromZIOOption {
              for
                _        <- +.acquire.unlessZIO(enabled.get)
                _        <- timeset.unlessZIO(enabled.get)
                _        <- \{
                  *.get.flatMap { s =>
                    %.update { m =>
                      val it = m(^ + key).asInstanceOf[(Boolean, +)]._2
                      if s eq null
                      then
                        m + (^ + key -> (true, it))
                      else
                        m + (^ + key -> (true, it.copy(_2 = it._2.copy(_4 = s))))
                    }
                  }
                }.unlessZIO(enabled.get)
                cb_fb_in <- continue.get.flatMap(_.await)
                _        <- Promise.make[Nothing, Option[<>]].flatMap(continue.set)
                _        <- enabled.set(false)
                _        <- if cb_fb_in eq None then sr.set(true) *> +.release *> -.await.exit *> ZIO.fail(None)
                            else
                              val (cbarrier, fiber, _, s) = cb_fb_in.get
                              cbarrier.await.exit *> fiber.join *> *.set(s).unless(s.isEmpty) *> `[]`.set(s)
              yield
                ()
            }.repeat(Schedule.recurUntilZIO(_ => sr.get))
            _  <- ZStream.fromZIO(sleep)
            _  <- ZStream.fromZIO(+.release)
          yield
            ()

        /**
          * modulo replication guard
          */
        def apply(rate: Rate)(key: String, `)(`: FiberRef[`)(`])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                 (using %, /, \)
                 (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          this(rate)(key, `)(`)(ZIO.unit)(!, ?, -, +, *)

        /**
          * modulo replication guard w/ pace
          */
        def apply(rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                 (using %, /, \)
                 (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          this(rate)(key, `)(`)(ZIO.sleep(pace))(!, ?, -, +, *)

        /**
          * modulo replication guard w/ code
          */
        def apply[T](rate: Rate)(key: String, `)(`: FiberRef[`)(`])(code: => Task[T])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                    (using %, /, \)
                    (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          this(rate)(key, `)(`)(exec(code).unit)(!, ?, -, +, *)

        /**
          * modulo replication guard w/ pace w/ code
          */
        def apply[T](rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(code: => Task[T])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                    (using %, /, \)
                    (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          this(rate)(key, `)(`)(exec(code) *> ZIO.sleep(pace))(!, ?, -, +, *)

      /**
        * replication guard
        */
      def apply(rate: Rate)(key: String, `)(`: FiberRef[`)(`])
               (using % : %, / : /, \ : \)
               (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                         ^ : String, `[]`: FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
        for
          _        <- ZStream.fromZIO(exclude(key))
          promise  <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]])
          continue <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]].flatMap(Ref.make))
          enabled  <- ZStream.fromZIO(Ref.make(true))
          `)(`     <- ZStream.fromZIO(`)(`.get)
          `][`     <- ZStream.fromZIO(`[]`.get)
          timestamp <- ZStream.fromZIO(currentTimeMillis.flatMap(Ref.make))
          _        <- ZStream.fromZIO(/.offer(^ -> key -> ((promise -> continue, `)(` -> `π-τ`, timestamp), (`None {}`, None, rate, `][`))))
          cb_fb_in <- ZStream.fromZIO(promise.await)
          if cb_fb_in ne None
          timeset   = currentTimeMillis.flatMap(timestamp.set)
          *  <- ZStream.fromZIO(Ref.make(null: `[]`))
          sr <- ZStream.fromZIO(Ref.make(false))
          _  <- ZStream.fromZIOOption {
            for
              _        <- timeset.unlessZIO(enabled.get)
              _        <- \{
                *.get.flatMap { s =>
                  %.update { m =>
                    val it = m(^ + key).asInstanceOf[(Boolean, +)]._2
                    if s eq null
                    then
                      m + (^ + key -> (true, it))
                    else
                      m + (^ + key -> (true, it.copy(_2 = it._2.copy(_4 = s))))
                  }
                }
              }.unlessZIO(enabled.get)
              cb_fb_in <- continue.get.flatMap(_.await)
              _        <- Promise.make[Nothing, Option[<>]].flatMap(continue.set)
              _        <- enabled.set(false)
              _        <- if cb_fb_in eq None then sr.set(true) *> ZIO.fail(None)
                          else
                            val (cbarrier, fiber, _, s) = cb_fb_in.get
                            cbarrier.await.exit *> fiber.join *> *.set(s).unless(s.isEmpty) *> `[]`.set(s)
            yield
              ()
          }.repeat(Schedule.recurUntilZIO(_ => sr.get))
        yield
          ()

      /**
        * replication guard w/ pace
        */
      def apply(rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])
               (using %, /, \)
               (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
        apply(rate)(key, `)(`).tap(_ => ZIO.sleep(pace))

      /**
        * replication guard w/ code
        */
      def apply[T](rate: Rate)(key: String, `)(`: FiberRef[`)(`])(code: => Task[T])
                  (using %, /, \)
                  (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
        apply(rate)(key, `)(`).tap(_ => exec(code))

      /**
        * replication guard w/ pace w/ code
        */
      def apply[T](rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(code: => Task[T])
                  (using %, /, \)
                  (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
        apply[T](rate)(key, `)(`)(code).tap(_ => ZIO.sleep(pace))

    /**
      * prefix
      */
    def apply(rate: Rate)(key: String, `)(`: FiberRef[`)(`])
             (using % : %, / : /)
             (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                       ^ : String, `[]`: FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
      for
        _        <- ZStream.fromZIO(exclude(key))
        promise  <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]])
        `)(`     <- ZStream.fromZIO(`)(`.get)
        `][`     <- ZStream.fromZIO(`[]`.get)
        timestamp <- ZStream.fromZIO(currentTimeMillis.flatMap(Ref.make))
        _        <- ZStream.fromZIO(/.offer(^ -> key -> ((promise -> null, `)(` -> `π-τ`, timestamp), (`None {}`, None, rate, `][`))))
        cb_fb_in <- ZStream.fromZIO(promise.await)
        if cb_fb_in ne None
        (cbarrier, fiber, _, s) = cb_fb_in.get
        _        <- ZStream.fromZIO(cbarrier.await.exit *> fiber.join *> `[]`.set(s))
      yield
        ()

    /**
      * prefix w/ pace
      */
    def apply(rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])
             (using %, /)
             (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
      apply(rate)(key, `)(`).tap(_ => ZIO.sleep(pace))

    /**
      * prefix w/ code
      */
    def apply[T](rate: Rate)(key: String, `)(`: FiberRef[`)(`])(code: => Task[T])
                (using %, /)
                (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
      apply(rate)(key, `)(`).tap(_ => exec(code))

    /**
      * prefix w/ pace w/ code
      */
    def apply[T](rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(code: => Task[T])
                (using %, /)
                (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
      apply[T](rate)(key, `)(`)(code).tap(_ => ZIO.sleep(pace))


  /**
    * names and values
    */
  implicit final class `()`(private val name: Any) { self =>

    private def map = `()`[Map[Int, `{}`]]

    def ====(that: `()`) =
      try
        this.map eq that.map
      catch _ =>
        this.name == that.name

    inline def `()`[T]: T = name.asInstanceOf[T]
    inline def `()`(using DummyImplicit): `()` = this

    object π:

      object `(!)`:

        object `(+)`:

          object `(ν)`:

            /**
              * bound output
              */
            private def output(rate: Rate)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(sleep: UIO[Unit])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                              (using % : %, / : /, \ : \)
                              (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                                        ^ : String, `[]`: FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
              for
                discard  <- if ! then ZStream.fromZIO(exclude(key)) *> ZStream.succeed(false)
                            else ZStream.fromZIO(?.await)
                _        <- if discard then ZStream.fromZIO(-.await.exit) else ZStream.unit
                if !discard
                promise  <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]])
                continue <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]].flatMap(Ref.make))
                _        <- if ! then ZStream.unit
                            else ZStream.fromZIO(promise.succeed(None))
                enabled  <- ZStream.fromZIO(promise.isDone.negate.flatMap(Ref.make))
                `)(`     <- ZStream.fromZIO(`)(`.get)
                `][`     <- ZStream.fromZIO(`[]`.get)
                timestamp <- ZStream.fromZIO(currentTimeMillis.flatMap(Ref.make))
                _        <- ZStream.fromZIO(/.offer(^ -> key -> ((promise -> continue, `)(` -> dir, timestamp), (map(dir.ord), Some(Left(())), rate, `][`))))
                cb_fb_in <- ZStream.fromZIO(promise.await)
                discard  <- if ! then ZStream.fromZIO(?.succeed(cb_fb_in eq None) *> ?.await)
                            else ZStream.succeed(false)
                _        <- if discard then ZStream.fromZIO(-.await.exit) else ZStream.unit
                if !discard
                timeset   = currentTimeMillis.flatMap(timestamp.set)
                sr <- ZStream.fromZIO(Ref.make(false))
                it <- ZStream.fromZIOOption {
                  for
                    _        <- +.acquire.unlessZIO(enabled.get)
                    _        <- timeset.unlessZIO(enabled.get)
                    _        <- \{
                      *.get.flatMap { s =>
                        %.update { m =>
                          val it = m(^ + key).asInstanceOf[(Boolean, +)]._2
                          if s eq null
                          then
                            m + (^ + key -> (true, it))
                          else
                            m + (^ + key -> (true, it.copy(_2 = it._2.copy(_4 = s))))
                        }
                      }
                    }.unlessZIO(enabled.get)
                    cb_fb_in <- continue.get.flatMap(_.await)
                    _        <- Promise.make[Nothing, Option[<>]].flatMap(continue.set)
                    _        <- enabled.set(false)
                    it       <- sΠ.ν()
                    _        <- if cb_fb_in eq None then sr.set(true) *> +.release *> -.await.exit *> ZIO.fail(None)
                                else
                                  val (cbarrier, fiber, input, s) = cb_fb_in.get
                                  input.set(it) *> cbarrier.await.exit *> fiber.join *> *.set(s).unless(s.isEmpty) *> `[]`.set(s)
                  yield
                    it
                }.repeat(Schedule.recurUntilZIO(_ => sr.get))
                _  <- ZStream.fromZIO(sleep)
                _  <- ZStream.fromZIO(+.release)
              yield
                it

            /**
              * modulo replication bound output guard
              */
            def apply(rate: Rate)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                     (using %, /, \)
                     (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
              output(rate)(key, `)(`)(dir)(ZIO.unit)(!, ?, -, +, *)

            /**
              * modulo replication bound output guard w/ pace
              */
            def apply(rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                     (using %, /, \)
                     (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
              output(rate)(key, `)(`)(dir)(ZIO.sleep(pace))(!, ?, -, +, *)

            /**
              * modulo replication bound output guard w/ code
              */
            def apply[T](rate: Rate)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: Task[T])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                        (using %, /, \)
                        (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
              output(rate)(key, `)(`)(dir)(exec(code).unit)(!, ?, -, +, *)

            /**
              * modulo replication bound output guard w/ pace w/ code
              */
            def apply[T](rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                        (using %, /, \)
                        (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
              output(rate)(key, `)(`)(dir)(exec(code) *> ZIO.sleep(pace))(!, ?, -, +, *)

          /**
            * constant output
            */
          private def output(rate: Rate, value: `()`)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(sleep: UIO[Unit])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                            (using % : %, / : /, \ : \)
                            (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                                      ^ : String, `[]`: FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
            for
              discard  <- if ! then ZStream.fromZIO(exclude(key)) *> ZStream.succeed(false)
                          else ZStream.fromZIO(?.await)
              _        <- if discard then ZStream.fromZIO(-.await.exit) else ZStream.unit
              if !discard
              promise  <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]])
              continue <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]].flatMap(Ref.make))
              _        <- if ! then ZStream.unit
                          else ZStream.fromZIO(promise.succeed(None))
              enabled  <- ZStream.fromZIO(promise.isDone.negate.flatMap(Ref.make))
              `)(`     <- ZStream.fromZIO(`)(`.get)
              `][`     <- ZStream.fromZIO(`[]`.get)
              timestamp <- ZStream.fromZIO(currentTimeMillis.flatMap(Ref.make))
              _        <- ZStream.fromZIO(/.offer(^ -> key -> ((promise -> continue, `)(` -> dir, timestamp), (map(dir.ord), Some(Left(())), rate, `][`))))
              cb_fb_in <- ZStream.fromZIO(promise.await)
              discard  <- if ! then ZStream.fromZIO(?.succeed(cb_fb_in eq None) *> ?.await)
                          else ZStream.succeed(false)
              _        <- if discard then ZStream.fromZIO(-.await.exit) else ZStream.unit
              if !discard
              timeset   = currentTimeMillis.flatMap(timestamp.set)
              sr <- ZStream.fromZIO(Ref.make(false))
              _  <- ZStream.fromZIOOption {
                for
                  _        <- +.acquire.unlessZIO(enabled.get)
                  _        <- timeset.unlessZIO(enabled.get)
                  _        <- \{
                    *.get.flatMap { s =>
                      %.update { m =>
                        val it = m(^ + key).asInstanceOf[(Boolean, +)]._2
                        if s eq null
                        then
                          m + (^ + key -> (true, it))
                        else
                          m + (^ + key -> (true, it.copy(_2 = it._2.copy(_4 = s))))
                      }
                    }
                  }.unlessZIO(enabled.get)
                  cb_fb_in <- continue.get.flatMap(_.await)
                  _        <- Promise.make[Nothing, Option[<>]].flatMap(continue.set)
                  _        <- enabled.set(false)
                  _        <- if cb_fb_in eq None then sr.set(true) *> +.release *> -.await.exit *> ZIO.fail(None)
                              else
                                val (cbarrier, fiber, input, s) = cb_fb_in.get
                                input.set(value) *> cbarrier.await.exit *> fiber.join *> *.set(s).unless(s.isEmpty) *> `[]`.set(s)
                yield
                  ()
              }.repeat(Schedule.recurUntilZIO(_ => sr.get))
              _  <- ZStream.fromZIO(sleep)
              _  <- ZStream.fromZIO(+.release)
            yield
              ()

          /**
            * modulo constant replication output guard
            */
          def apply(rate: Rate, value: `()`)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                   (using %, /, \)
                   (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
            output(rate, value)(key, `)(`)(dir)(ZIO.unit)(!, ?, -, +, *)

          /**
            * modulo constant replication output guard w/ pace
            */
          def apply(rate: Rate, pace: Duration, value: `()`)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                   (using %, /, \)
                   (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
            output(rate, value)(key, `)(`)(dir)(ZIO.sleep(pace))(!, ?, -, +, *)

          /**
            * modulo constant replication output guard w/ code
            */
          def apply[T](rate: Rate, value: `()`)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                      (using %, /, \)
                      (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
            output(rate, value)(key, `)(`)(dir)(exec(code).unit)(!, ?, -, +, *)

          /**
            * modulo constant replication output guard w/ pace w/ code
            */
          def apply[T](rate: Rate, pace: Duration, value: `()`)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                      (using %, /, \)
                      (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
            output(rate, value)(key, `)(`)(dir)(exec(code) *> ZIO.sleep(pace))(!, ?, -, +, *)

          object `(*)`:

            /**
              * modulo variable replication output guard
              */
            def apply[S: ClassTag](_1: 1)(rate: Rate, value: => S)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                                         (using DummyImplicit)
                                         (using %, /, \)
                                         (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
              if classTag[S].runtimeClass eq self.getClass
              then
                self.π.`(!)`.`(+)`(rate, value.asInstanceOf[`()`])(key, `)(`)(dir)(!, ?, -, +, *)
              else
                apply[S](1)(rate, ZIO.attempt(value))(key, `)(`)(dir)(!, ?, -, +, *)

            /**
              * modulo variable replication output guard w/ pace
              */
            def apply[S: ClassTag](_2: 2)(rate: Rate, pace: Duration, value: => S)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                                         (using DummyImplicit)
                                         (using %, /, \)
                                         (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
              if classTag[S].runtimeClass eq self.getClass
              then
                self.π.`(!)`.`(+)`(rate, pace, value.asInstanceOf[`()`])(key, `)(`)(dir)(!, ?, -, +, *)
              else
                apply[S](2)(rate, pace, ZIO.attempt(value))(key, `)(`)(dir)(!, ?, -, +, *)

            /**
              * modulo variable replication output guard w/ code
              */
            def apply[S: ClassTag, T](_3: 3)(rate: Rate, value: => S)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                                            (using DummyImplicit)
                                            (using %, /, \)
                                            (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
              if classTag[S].runtimeClass eq self.getClass
              then
                self.π.`(!)`.`(+)`(rate, value.asInstanceOf[`()`])(key, `)(`)(dir)(code)(!, ?, -, +, *)
              else
                apply[S, T](3)(rate, ZIO.attempt(value))(key, `)(`)(dir)(code)(!, ?, -, +, *)

            /**
              * modulo variable replication output guard w/ pace w/ code
              */
            def apply[S: ClassTag, T](_4: 4)(rate: Rate, pace: Duration, value: => S)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                                            (using DummyImplicit)
                                            (using %, /, \)
                                            (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
              if classTag[S].runtimeClass eq self.getClass
              then
                self.π.`(!)`.`(+)`(rate, pace, value.asInstanceOf[`()`])(key, `)(`)(dir)(code)(!, ?, -, +, *)
              else
                apply[S, T](4)(rate, pace, ZIO.attempt(value))(key, `)(`)(dir)(code)(!, ?, -, +, *)

            /**
              * variable output
              */
            private def output[S](rate: Rate, value: => Task[S])(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(sleep: UIO[Unit])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                                 (using % : %, / : /, \ : \)
                                 (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                                           ^ : String, `[]`: FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
              for
                discard  <- if ! then ZStream.fromZIO(exclude(key)) *> ZStream.succeed(false)
                            else ZStream.fromZIO(?.await)
                _        <- if discard then ZStream.fromZIO(-.await.exit) else ZStream.unit
                if !discard
                promise  <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]])
                continue <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]].flatMap(Ref.make))
                _        <- if ! then ZStream.unit
                            else ZStream.fromZIO(promise.succeed(None))
                enabled  <- ZStream.fromZIO(promise.isDone.negate.flatMap(Ref.make))
                `)(`     <- ZStream.fromZIO(`)(`.get)
                `][`     <- ZStream.fromZIO(`[]`.get)
                timestamp <- ZStream.fromZIO(currentTimeMillis.flatMap(Ref.make))
                _        <- ZStream.fromZIO(/.offer(^ -> key -> ((promise -> continue, `)(` -> dir, timestamp), (map(dir.ord), Some(Left(())), rate, `][`))))
                cb_fb_in <- ZStream.fromZIO(promise.await)
                discard  <- if ! then ZStream.fromZIO(?.succeed(cb_fb_in eq None) *> ?.await)
                            else ZStream.succeed(false)
                _        <- if discard then ZStream.fromZIO(-.await.exit) else ZStream.unit
                if !discard
                timeset   = currentTimeMillis.flatMap(timestamp.set)
                sr <- ZStream.fromZIO(Ref.make(false))
                _  <- ZStream.fromZIOOption {
                  for
                    _        <- +.acquire.unlessZIO(enabled.get)
                    _        <- timeset.unlessZIO(enabled.get)
                    _        <- \{
                      *.get.flatMap { s =>
                        %.update { m =>
                          val it = m(^ + key).asInstanceOf[(Boolean, +)]._2
                          if s eq null
                          then
                            m + (^ + key -> (true, it))
                          else
                            m + (^ + key -> (true, it.copy(_2 = it._2.copy(_4 = s))))
                        }
                      }
                    }.unlessZIO(enabled.get)
                    cb_fb_in <- continue.get.flatMap(_.await)
                    _        <- Promise.make[Nothing, Option[<>]].flatMap(continue.set)
                    _        <- enabled.set(false)
                    _        <- if cb_fb_in eq None then sr.set(true) *> +.release *> -.await.exit *> ZIO.fail(None)
                                else
                                  val (cbarrier, fiber, input, s) = cb_fb_in.get
                                  (value: UIO[S]).map(new `()`(_)).flatMap(input.set(_) *> cbarrier.await.exit *> fiber.join *> *.set(s).unless(s.isEmpty) *> `[]`.set(s))
                  yield
                    ()
                }.repeat(Schedule.recurUntilZIO(_ => sr.get))
                _  <- ZStream.fromZIO(sleep)
                _  <- ZStream.fromZIO(+.release)
              yield
                ()

            /**
              * modulo variable replication output guard
              */
            def apply[S: ClassTag](_1: 1)(rate: Rate, value: => Task[S])(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                                         (using %, /, \)
                                         (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
              if classTag[S].runtimeClass eq self.getClass
              then
                ZStream.fromZIO(ZIO.suspendSucceed(value.asInstanceOf[Task[`()`]]: UIO[`()`])).flatMap(self.π.`(!)`.`(+)`(rate, _)(key, `)(`)(dir)(!, ?, -, +, *))
              else
                output[S](rate, value)(key, `)(`)(dir)(ZIO.unit)(!, ?, -, +, *)

            /**
              * modulo variable replication output guard w/ pace
              */
            def apply[S: ClassTag](_2: 2)(rate: Rate, pace: Duration, value: => Task[S])(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                                         (using % : %, / : /, \ : \)
                                         (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                                                   ^ : String, `[]`: FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
              if classTag[S].runtimeClass eq self.getClass
              then
                ZStream.fromZIO(ZIO.suspendSucceed(value.asInstanceOf[Task[`()`]]: UIO[`()`])).flatMap(self.π.`(!)`.`(+)`(rate, pace, _)(key, `)(`)(dir)(!, ?, -, +, *))
              else
                output[S](rate, value)(key, `)(`)(dir)(ZIO.sleep(pace))(!, ?, -, +, *)

            /**
              * modulo variable replication output guard w/ code
              */
            def apply[S: ClassTag, T](_3: 3)(rate: Rate, value: => Task[S])(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                                            (using %, /, \)
                                            (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
              if classTag[S].runtimeClass eq self.getClass
              then
                ZStream.fromZIO(ZIO.suspendSucceed(value.asInstanceOf[Task[`()`]]: UIO[`()`])).flatMap(self.π.`(!)`.`(+)`(rate, _)(key, `)(`)(dir)(code)(!, ?, -, +, *))
              else
                output[S](rate, value)(key, `)(`)(dir)(exec(code).unit)(!, ?, -, +, *)

            /**
              * modulo variable replication output guard w/ pace w/ code
              */
            def apply[S: ClassTag, T](_4: 4)(rate: Rate, pace: Duration, value: => Task[S])(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                                            (using %, /, \)
                                            (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
              if classTag[S].runtimeClass eq self.getClass
              then
                ZStream.fromZIO(ZIO.suspendSucceed(value.asInstanceOf[Task[`()`]]: UIO[`()`])).flatMap(self.π.`(!)`.`(+)`(rate, pace, _)(key, `)(`)(dir)(code)(!, ?, -, +, *))
              else
                output[S](rate, value)(key, `)(`)(dir)(exec(code) *> ZIO.sleep(pace))(!, ?, -, +, *)

          /**
            * input
            */
          private def input(rate: Rate)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(sleep: UIO[Unit])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                           (using % : %, / : /, \ : \)
                           (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                                     ^ : String, `[]`: FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
            for
              discard  <- if ! then ZStream.fromZIO(exclude(key)) *> ZStream.succeed(false)
                          else ZStream.fromZIO(?.await)
              _        <- if discard then ZStream.fromZIO(-.await.exit) else ZStream.unit
              if !discard
              promise  <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]])
              continue <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]].flatMap(Ref.make))
              _        <- if ! then ZStream.unit
                          else ZStream.fromZIO(promise.succeed(None))
              enabled  <- ZStream.fromZIO(promise.isDone.negate.flatMap(Ref.make))
              `)(`     <- ZStream.fromZIO(`)(`.get)
              `][`     <- ZStream.fromZIO(`[]`.get)
              result   <- ZStream.fromZIO(Ref.make[`()`](null))
              timestamp <- ZStream.fromZIO(currentTimeMillis.flatMap(Ref.make))
              _        <- ZStream.fromZIO(/.offer(^ -> key -> ((promise -> continue, `)(` -> dir, timestamp), (map(dir.ord), Some(Right(result)), rate, `][`))))
              cb_fb_in <- ZStream.fromZIO(promise.await)
              discard  <- if ! then ZStream.fromZIO(?.succeed(cb_fb_in eq None) *> ?.await)
                          else ZStream.succeed(false)
              _        <- if discard then ZStream.fromZIO(-.await.exit) else ZStream.unit
              if !discard
              timeset   = currentTimeMillis.flatMap(timestamp.set)
              sr <- ZStream.fromZIO(Ref.make(false))
              it <- ZStream.fromZIOOption {
                for
                  _        <- +.acquire.unlessZIO(enabled.get)
                  _        <- timeset.unlessZIO(enabled.get)
                  _        <- \{
                    *.get.flatMap { s =>
                      %.update { m =>
                        val it = m(^ + key).asInstanceOf[(Boolean, +)]._2
                        if s eq null
                        then
                          m + (^ + key -> (true, it))
                        else
                          m + (^ + key -> (true, it.copy(_2 = it._2.copy(_4 = s))))
                      }
                    }
                  }.unlessZIO(enabled.get)
                  cb_fb_in <- continue.get.flatMap(_.await)
                  _        <- Promise.make[Nothing, Option[<>]].flatMap(continue.set)
                  _        <- enabled.set(false)
                  it       <- if cb_fb_in eq None then sr.set(true) *> +.release *> -.await.exit *> ZIO.fail(None)
                              else
                                val (cbarrier, fiber, _, s) = cb_fb_in.get
                                cbarrier.await.exit *> fiber.join *> *.set(s).unless(s.isEmpty) *> `[]`.set(s) *> result.get
                yield
                  it
              }.repeat(Schedule.recurUntilZIO(_ => sr.get))
              _  <- ZStream.fromZIO(sleep)
              _  <- ZStream.fromZIO(+.release)
            yield
              it

          /**
            * input w/ code
            */
          private def input[T](rate: Rate)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: T => Task[T])(sleep: UIO[Unit])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                           (using % : %, / : /, \ : \)
                           (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                                     ^ : String, `[]`: FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
            for
              discard  <- if ! then ZStream.fromZIO(exclude(key)) *> ZStream.succeed(false)
                          else ZStream.fromZIO(?.await)
              _        <- if discard then ZStream.fromZIO(-.await.exit) else ZStream.unit
              if !discard
              promise  <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]])
              continue <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]].flatMap(Ref.make))
              _        <- if ! then ZStream.unit
                          else ZStream.fromZIO(promise.succeed(None))
              enabled  <- ZStream.fromZIO(promise.isDone.negate.flatMap(Ref.make))
              `)(`     <- ZStream.fromZIO(`)(`.get)
              `][`     <- ZStream.fromZIO(`[]`.get)
              result   <- ZStream.fromZIO(Ref.make[`()`](null))
              timestamp <- ZStream.fromZIO(currentTimeMillis.flatMap(Ref.make))
              _        <- ZStream.fromZIO(/.offer(^ -> key -> ((promise -> continue, `)(` -> dir, timestamp), (map(dir.ord), Some(Right(result)), rate, `][`))))
              cb_fb_in <- ZStream.fromZIO(promise.await)
              discard  <- if ! then ZStream.fromZIO(?.succeed(cb_fb_in eq None) *> ?.await)
                          else ZStream.succeed(false)
              _        <- if discard then ZStream.fromZIO(-.await.exit) else ZStream.unit
              if !discard
              timeset   = currentTimeMillis.flatMap(timestamp.set)
              sr <- ZStream.fromZIO(Ref.make(false))
              it <- ZStream.fromZIOOption {
                for
                  _        <- +.acquire.unlessZIO(enabled.get)
                  _        <- timeset.unlessZIO(enabled.get)
                  _        <- \{
                    *.get.flatMap { s =>
                      %.update { m =>
                        val it = m(^ + key).asInstanceOf[(Boolean, +)]._2
                        if s eq null
                        then
                          m + (^ + key -> (true, it))
                        else
                          m + (^ + key -> (true, it.copy(_2 = it._2.copy(_4 = s))))
                      }
                    }
                  }.unlessZIO(enabled.get)
                  cb_fb_in <- continue.get.flatMap(_.await)
                  _        <- Promise.make[Nothing, Option[<>]].flatMap(continue.set)
                  _        <- enabled.set(false)
                  it       <- if cb_fb_in eq None then sr.set(true) *> +.release *> -.await.exit *> ZIO.fail(None)
                              else
                                val (cbarrier, fiber, _, s) = cb_fb_in.get
                                cbarrier.await.exit *> fiber.join *> *.set(s).unless(s.isEmpty) *> `[]`.set(s) *> result.get.map(_.`()`[T]).map((code andThen exec)(_).map(new `()`(_)))
                yield
                  it
              }.repeat(Schedule.recurUntilZIO(_ => sr.get))
              _  <- ZStream.fromZIO(sleep)
              _  <- ZStream.fromZIO(+.release)
            yield
              it

          /**
            * modulo replication input guard
            */
          def apply(rate: Rate)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                   (using %, /, \)
                   (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
            input(rate)(key, `)(`)(dir)(ZIO.unit)(!, ?, -, +, *)

          /**
            * modulo replication input guard w/ pace
            */
          def apply(rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                   (using %, /, \)
                   (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
            input(rate)(key, `)(`)(dir)(ZIO.sleep(pace))(!, ?, -, +, *)

          /**
            * modulo replication input guard w/ code
            */
          def apply[T](rate: Rate)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: T => Task[T])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                      (using %, /, \)
                      (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
            input[T](rate)(key, `)(`)(dir)(code)(ZIO.unit)(!, ?, -, +, *)

          /**
            * modulo replication input guard w/ pace w/ code
            */
          def apply[T](rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: T => Task[T])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                      (using %, /, \)
                      (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
            input[T](rate)(key, `)(`)(dir)(code)(ZIO.sleep(pace))(!, ?, -, +, *)

        object `(ν)`:

          /**
            * replication bound output guard
            */
          def apply(rate: Rate)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)
                   (using % : %, / : /, \ : \)
                   (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                             ^ : String, `[]`: FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
            for
              _        <- ZStream.fromZIO(exclude(key))
              promise  <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]])
              continue <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]].flatMap(Ref.make))
              enabled  <- ZStream.fromZIO(Ref.make(true))
              `)(`     <- ZStream.fromZIO(`)(`.get)
              `][`     <- ZStream.fromZIO(`[]`.get)
              timestamp <- ZStream.fromZIO(currentTimeMillis.flatMap(Ref.make))
              _        <- ZStream.fromZIO(/.offer(^ -> key -> ((promise -> continue, `)(` -> dir, timestamp), (map(dir.ord), Some(Left(())), rate, `][`))))
              cb_fb_in <- ZStream.fromZIO(promise.await)
              if cb_fb_in ne None
              timeset   = currentTimeMillis.flatMap(timestamp.set)
              *  <- ZStream.fromZIO(Ref.make(null: `[]`))
              sr <- ZStream.fromZIO(Ref.make(false))
              it <- ZStream.fromZIOOption {
                for
                  _        <- timeset.unlessZIO(enabled.get)
                  _        <- \{
                    *.get.flatMap { s =>
                      %.update { m =>
                        val it = m(^ + key).asInstanceOf[(Boolean, +)]._2
                        if s eq null
                        then
                          m + (^ + key -> (true, it))
                        else
                          m + (^ + key -> (true, it.copy(_2 = it._2.copy(_4 = s))))
                      }
                    }
                  }.unlessZIO(enabled.get)
                  cb_fb_in <- continue.get.flatMap(_.await)
                  _        <- Promise.make[Nothing, Option[<>]].flatMap(continue.set)
                  _        <- enabled.set(false)
                  it       <- sΠ.ν()
                  _        <- if cb_fb_in eq None then sr.set(true) *> ZIO.fail(None)
                              else
                                val (cbarrier, fiber, input, s) = cb_fb_in.get
                                input.set(it) *> cbarrier.await.exit *> fiber.join *> *.set(s).unless(s.isEmpty) *> `[]`.set(s)
                yield
                  it
              }.repeat(Schedule.recurUntilZIO(_ => sr.get))
            yield
              it

          /**
            * replication bound output guard w/ pace
            */
          def apply(rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)
                   (using %, /, \)
                   (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
            apply(rate)(key, `)(`)(dir).tap(_ => ZIO.sleep(pace))

          /**
            * replication bound output guard w/ code
            */
          def apply[T](rate: Rate)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])
                      (using %, /, \)
                      (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
            apply(rate)(key, `)(`)(dir).tap(_ => exec(code))

          /**
            * replication bound output guard w/ pace w/ code
            */
          def apply[T](rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])
                      (using %, /, \)
                      (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
            apply[T](rate)(key, `)(`)(dir)(code).tap(_ => ZIO.sleep(pace))

        /**
          * constant replication output guard
          */
        def apply(rate: Rate, value: `()`)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)
                 (using % : %, / : /, \ : \)
                 (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                           ^ : String, `[]`: FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          for
            _        <- ZStream.fromZIO(exclude(key))
            promise  <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]])
            continue <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]].flatMap(Ref.make))
            enabled  <- ZStream.fromZIO(Ref.make(true))
            `)(`     <- ZStream.fromZIO(`)(`.get)
            `][`     <- ZStream.fromZIO(`[]`.get)
            timestamp <- ZStream.fromZIO(currentTimeMillis.flatMap(Ref.make))
            _        <- ZStream.fromZIO(/.offer(^ -> key -> ((promise -> continue, `)(` -> dir, timestamp), (map(dir.ord), Some(Left(())), rate, `][`))))
            cb_fb_in <- ZStream.fromZIO(promise.await)
            if cb_fb_in ne None
            timeset   = currentTimeMillis.flatMap(timestamp.set)
            *  <- ZStream.fromZIO(Ref.make(null: `[]`))
            sr <- ZStream.fromZIO(Ref.make(false))
            _  <- ZStream.fromZIOOption {
              for
                _        <- timeset.unlessZIO(enabled.get)
                _        <- \{
                  *.get.flatMap { s =>
                    %.update { m =>
                      val it = m(^ + key).asInstanceOf[(Boolean, +)]._2
                      if s eq null
                      then
                        m + (^ + key -> (true, it))
                      else
                        m + (^ + key -> (true, it.copy(_2 = it._2.copy(_4 = s))))
                    }
                  }
                }.unlessZIO(enabled.get)
                cb_fb_in <- continue.get.flatMap(_.await)
                _        <- Promise.make[Nothing, Option[<>]].flatMap(continue.set)
                _        <- enabled.set(false)
                _        <- if cb_fb_in eq None then sr.set(true) *> ZIO.fail(None)
                            else
                              val (cbarrier, fiber, input, s) = cb_fb_in.get
                              input.set(value) *> cbarrier.await.exit *> fiber.join *> *.set(s).unless(s.isEmpty) *> `[]`.set(s)
              yield
                ()
            }.repeat(Schedule.recurUntilZIO(_ => sr.get))
          yield
            ()

        /**
          * constant replication output guard w/ pace
          */
        def apply(rate: Rate, pace: Duration, value: `()`)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)
                 (using %, /, \)
                 (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          apply(rate, value)(key, `)(`)(dir).tap(_ => ZIO.sleep(pace))

        /**
          * constant replication output guard w/ code
          */
        def apply[T](rate: Rate, value: `()`)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])
                 (using %, /, \)
                 (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          apply(rate, value)(key, `)(`)(dir).tap(_ => exec(code))

        /**
          * constant replication output guard w/ pace w/ code
          */
        def apply[T](rate: Rate, pace: Duration, value: `()`)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])
                 (using %, /, \)
                 (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          apply[T](rate, value)(key, `)(`)(dir)(code).tap(_ => ZIO.sleep(pace))

        object `(*)`:

          /**
            * variable replication output guard
            */
          def apply[S: ClassTag](_1: 1)(rate: Rate, value: => S)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)
                                       (using DummyImplicit)
                                       (using %, /, \)
                                       (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
            if classTag[S].runtimeClass eq self.getClass
            then
              self.π.`(!)`(rate, value.asInstanceOf[`()`])(key, `)(`)(dir)
            else
              apply[S](1)(rate, ZIO.attempt(value))(key, `)(`)(dir)

          /**
            * variable replication output guard w/ pace
            */
          def apply[S: ClassTag](_2: 2)(rate: Rate, pace: Duration, value: => S)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)
                                       (using DummyImplicit)
                                       (using %, /, \)
                                       (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
            if classTag[S].runtimeClass eq self.getClass
            then
              self.π.`(!)`(rate, pace, value.asInstanceOf[`()`])(key, `)(`)(dir)
            else
              apply[S](2)(rate, pace, ZIO.attempt(value))(key, `)(`)(dir)

          /**
            * variable replication output guard w/ code
            */
          def apply[S: ClassTag, T](_3: 3)(rate: Rate, value: => S)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])
                                          (using DummyImplicit)
                                          (using %, /, \)
                                          (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
            if classTag[S].runtimeClass eq self.getClass
            then
              self.π.`(!)`(rate, value.asInstanceOf[`()`])(key, `)(`)(dir)(code)
            else
              apply[S, T](3)(rate, ZIO.attempt(value))(key, `)(`)(dir)(code)

          /**
            * variable replication output guard w/ pace w/ code
            */
          def apply[S: ClassTag, T](_4: 4)(rate: Rate, pace: Duration, value: => S)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])
                                          (using DummyImplicit)
                                          (using %, /, \)
                                          (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
            if classTag[S].runtimeClass eq self.getClass
            then
              self.π.`(!)`(rate, pace, value.asInstanceOf[`()`])(key, `)(`)(dir)(code)
            else
              apply[S, T](4)(rate, pace, ZIO.attempt(value))(key, `)(`)(dir)(code)

          /**
            * variable replication output guard
            */
          def apply[S: ClassTag](_1: 1)(rate: Rate, value: => Task[S])(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)
                                       (using % : %, / : /, \ : \)
                                       (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                                                 ^ : String, `[]`: FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
            if classTag[S].runtimeClass eq self.getClass
            then
              ZStream.fromZIO(ZIO.suspendSucceed(value.asInstanceOf[Task[`()`]]: UIO[`()`])).flatMap(self.π.`(!)`(rate, _)(key, `)(`)(dir))
            else
              for
                _        <- ZStream.fromZIO(exclude(key))
                promise  <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]])
                continue <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]].flatMap(Ref.make))
                enabled  <- ZStream.fromZIO(Ref.make(true))
                `)(`     <- ZStream.fromZIO(`)(`.get)
                `][`     <- ZStream.fromZIO(`[]`.get)
                timestamp <- ZStream.fromZIO(currentTimeMillis.flatMap(Ref.make))
                _        <- ZStream.fromZIO(/.offer(^ -> key -> ((promise -> continue, `)(` -> dir, timestamp), (map(dir.ord), Some(Left(())), rate, `][`))))
                cb_fb_in <- ZStream.fromZIO(promise.await)
                if cb_fb_in ne None
                timeset   = currentTimeMillis.flatMap(timestamp.set)
                *  <- ZStream.fromZIO(Ref.make(null: `[]`))
                sr <- ZStream.fromZIO(Ref.make(false))
                _  <- ZStream.fromZIOOption {
                  for
                    _        <- timeset.unlessZIO(enabled.get)
                    _        <- \{
                      *.get.flatMap { s =>
                        %.update { m =>
                          val it = m(^ + key).asInstanceOf[(Boolean, +)]._2
                          if s eq null
                          then
                            m + (^ + key -> (true, it))
                          else
                            m + (^ + key -> (true, it.copy(_2 = it._2.copy(_4 = s))))
                        }
                      }
                    }.unlessZIO(enabled.get)
                    cb_fb_in <- continue.get.flatMap(_.await)
                    _        <- Promise.make[Nothing, Option[<>]].flatMap(continue.set)
                    _        <- enabled.set(false)
                    _        <- if cb_fb_in eq None then sr.set(true) *> ZIO.fail(None)
                                else
                                  val (cbarrier, fiber, input, s) = cb_fb_in.get
                                  (value: UIO[S]).map(new `()`(_)).flatMap(input.set(_) *> cbarrier.await.exit *> fiber.join *> *.set(s).unless(s.isEmpty) *> `[]`.set(s))
                  yield
                    ()
                }.repeat(Schedule.recurUntilZIO(_ => sr.get))
              yield
                ()

          /**
            * variable replication output guard w/ pace
            */
          def apply[S: ClassTag](_2: 2)(rate: Rate, pace: Duration, value: => Task[S])(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)
                                       (using %, /, \)
                                       (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
            apply[S](1)(rate, value)(key, `)(`)(dir).tap(_ => ZIO.sleep(pace))

          /**
            * variable replication output guard w/ code
            */
          def apply[S: ClassTag, T](_3: 3)(rate: Rate, value: => Task[S])(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])
                                          (using %, /, \)
                                          (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
            apply[S](1)(rate, value)(key, `)(`)(dir).tap(_ => exec(code))

          /**
            * variable replication output guard w/ pace w/ code
            */
          def apply[S: ClassTag, T](_4: 4)(rate: Rate, pace: Duration, value: => Task[S])(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])
                                          (using %, /, \)
                                          (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
            apply[S, T](3)(rate, value)(key, `)(`)(dir)(code).tap(_ => ZIO.sleep(pace))

        /**
          * replication input guard
          */
        def apply(rate: Rate)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)
                 (using % : %, / : /, \ : \)
                 (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                           ^ : String, `[]`: FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
          for
            _        <- ZStream.fromZIO(exclude(key))
            promise  <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]])
            continue <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]].flatMap(Ref.make))
            enabled  <- ZStream.fromZIO(Ref.make(true))
            `)(`     <- ZStream.fromZIO(`)(`.get)
            `][`     <- ZStream.fromZIO(`[]`.get)
            result   <- ZStream.fromZIO(Ref.make[`()`](null))
            timestamp <- ZStream.fromZIO(currentTimeMillis.flatMap(Ref.make))
            _        <- ZStream.fromZIO(/.offer(^ -> key -> ((promise -> continue, `)(` -> dir, timestamp), (map(dir.ord), Some(Right(result)), rate, `][`))))
            cb_fb_in <- ZStream.fromZIO(promise.await)
            if cb_fb_in ne None
            timeset   = currentTimeMillis.flatMap(timestamp.set)
            *  <- ZStream.fromZIO(Ref.make(null: `[]`))
            sr <- ZStream.fromZIO(Ref.make(false))
            it <- ZStream.fromZIOOption {
              for
                _        <- timeset.unlessZIO(enabled.get)
                _        <- \{
                  *.get.flatMap { s =>
                    %.update { m =>
                      val it = m(^ + key).asInstanceOf[(Boolean, +)]._2
                      if s eq null
                      then
                        m + (^ + key -> (true, it))
                      else
                        m + (^ + key -> (true, it.copy(_2 = it._2.copy(_4 = s))))
                    }
                  }
                }.unlessZIO(enabled.get)
                cb_fb_in <- continue.get.flatMap(_.await)
                _        <- Promise.make[Nothing, Option[<>]].flatMap(continue.set)
                _        <- enabled.set(false)
                it       <- if cb_fb_in eq None then sr.set(true) *> ZIO.fail(None)
                            else
                              val (cbarrier, fiber, _, s) = cb_fb_in.get
                              cbarrier.await.exit *> fiber.join *> *.set(s).unless(s.isEmpty) *> `[]`.set(s) *> result.get
              yield
                it
            }.repeat(Schedule.recurUntilZIO(_ => sr.get))
          yield
            it

        /**
          * replication input guard w/ pace
          */
        def apply(rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)
                 (using %, /, \)
                 (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
          apply(rate)(key, `)(`)(dir).tap(_ => ZIO.sleep(pace))

        /**
          * replication input guard w/ code
          */
        def apply[T](rate: Rate)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: T => Task[T])
                    (using %, /, \)
                    (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
          apply(rate)(key, `)(`)(dir).map(_.`()`[T]).mapZIO((code andThen exec)(_).map(new `()`(_)))

        /**
          * replication input guard w/ pace w/ code
          */
        def apply[T](rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: T => Task[T])
                    (using %, /, \)
                    (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
          apply[T](rate)(key, `)(`)(dir)(code).tap(_ => ZIO.sleep(pace))

      object `(ν)`:

        /**
          * bound output prefix
          */
        def apply(rate: Rate)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)
                 (using % : %, / : /)
                 (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                           ^ : String, `[]`: FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
          for
            _        <- ZStream.fromZIO(exclude(key))
            promise  <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]])
            `)(`     <- ZStream.fromZIO(`)(`.get)
            `][`     <- ZStream.fromZIO(`[]`.get)
            timestamp <- ZStream.fromZIO(currentTimeMillis.flatMap(Ref.make))
            _        <- ZStream.fromZIO(/.offer(^ -> key -> ((promise -> null, `)(` -> dir, timestamp), (map(dir.ord), Some(Left(())), rate, `][`))))
            cb_fb_in <- ZStream.fromZIO(promise.await)
            if cb_fb_in ne None
            (cbarrier, fiber, input, s) = cb_fb_in.get
            it <- sΠ.ν
            _  <- ZStream.fromZIO(input.set(it) *> cbarrier.await.exit *> fiber.join *> `[]`.set(s))
          yield
            it

        /**
          * bound output prefix w/ pace
          */
        def apply(rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)
                 (using %, /)
                 (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
          apply(rate)(key, `)(`)(dir).tap(_ => ZIO.sleep(pace))

        /**
          * bound output prefix w/ code
          */
        def apply[T](rate: Rate)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])
                    (using %, /)
                    (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
          apply(rate)(key, `)(`)(dir).tap(_ => exec(code))

        /**
          * bound output prefix w/ pace w/ code
          */
        def apply[T](rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])
                    (using %, /)
                    (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
          apply[T](rate)(key, `)(`)(dir)(code).tap(_ => ZIO.sleep(pace))

      /**
        * constant output prefix
        */
      def apply(rate: Rate, value: `()`)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)
               (using % : %, / : /)
               (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                         ^ : String, `[]`: FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
        for
          _        <- ZStream.fromZIO(exclude(key))
          promise  <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]])
          `)(`     <- ZStream.fromZIO(`)(`.get)
          `][`     <- ZStream.fromZIO(`[]`.get)
          timestamp <- ZStream.fromZIO(currentTimeMillis.flatMap(Ref.make))
          _        <- ZStream.fromZIO(/.offer(^ -> key -> ((promise -> null, `)(` -> dir, timestamp), (map(dir.ord), Some(Left(())), rate, `][`))))
          cb_fb_in <- ZStream.fromZIO(promise.await)
          if cb_fb_in ne None
          (cbarrier, fiber, input, s) = cb_fb_in.get
          _  <- ZStream.fromZIO(input.set(value) *> cbarrier.await.exit *> fiber.join *> `[]`.set(s))
        yield
          ()

      /**
        * constant output prefix w/ pace
        */
      def apply(rate: Rate, pace: Duration, value: `()`)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)
               (using %, /)
               (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          apply(rate, value)(key, `)(`)(dir).tap(_ => ZIO.sleep(pace))

      /**
        * constant output prefix w/ code
        */
      def apply[T](rate: Rate, value: `()`)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])
                  (using %, /)
                  (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
        apply(rate, value)(key, `)(`)(dir).tap(_ => exec(code))

      /**
        * constant output prefix w/ pace w/ code
        */
      def apply[T](rate: Rate, pace: Duration, value: `()`)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])
                  (using %, /)
                  (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
        apply[T](rate, value)(key, `)(`)(dir)(code).tap(_ => ZIO.sleep(pace))

      object `(*)`:

        /**
          * variable output prefix
          */
        def apply[S: ClassTag](_1: 1)(rate: Rate, value: => S)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)
                                     (using DummyImplicit)
                                     (using %, /)
                                     (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          if classTag[S].runtimeClass eq self.getClass
          then
            self.π(rate, value.asInstanceOf[`()`])(key, `)(`)(dir)
          else
            apply[S](1)(rate, ZIO.attempt(value))(key, `)(`)(dir)

        /**
          * variable output prefix w/ pace
          */
        def apply[S: ClassTag](_2: 2)(rate: Rate, pace: Duration, value: => S)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)
                                     (using DummyImplicit)
                                     (using %, /)
                                     (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          if classTag[S].runtimeClass eq self.getClass
          then
            self.π(rate, pace, value.asInstanceOf[`()`])(key, `)(`)(dir)
          else
            apply[S](2)(rate, pace, ZIO.attempt(value))(key, `)(`)(dir)

        /**
          * variable output prefix w/ code
          */
        def apply[S: ClassTag, T](_3: 3)(rate: Rate, value: => S)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])
                                        (using DummyImplicit)
                                        (using %, /)
                                        (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          if classTag[S].runtimeClass eq self.getClass
          then
            self.π(rate, value.asInstanceOf[`()`])(key, `)(`)(dir)(code)
          else
            apply[S, T](3)(rate, ZIO.attempt(value))(key, `)(`)(dir)(code)

        /**
          * variable output prefix w/ pace w/ code
          */
        def apply[S: ClassTag, T](_4: 4)(rate: Rate, pace: Duration, value: => S)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])
                                        (using DummyImplicit)
                                        (using %, /)
                                        (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          if classTag[S].runtimeClass eq self.getClass
          then
            self.π(rate, pace, value.asInstanceOf[`()`])(key, `)(`)(dir)(code)
          else
            apply[S, T](4)(rate, pace, ZIO.attempt(value))(key, `)(`)(dir)(code)

        /**
          * variable output prefix
          */
        def apply[S: ClassTag](_1: 1)(rate: Rate, value: => Task[S])(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)
                                     (using % : %, / : /)
                                     (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                                               ^ : String, `[]`: FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          if classTag[S].runtimeClass eq self.getClass
          then
            ZStream.fromZIO(ZIO.suspendSucceed(value.asInstanceOf[Task[`()`]]: UIO[`()`])).flatMap(self.π(rate, _)(key, `)(`)(dir))
          else
            for
              _        <- ZStream.fromZIO(exclude(key))
              promise  <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]])
              `)(`     <- ZStream.fromZIO(`)(`.get)
              `][`     <- ZStream.fromZIO(`[]`.get)
              timestamp <- ZStream.fromZIO(currentTimeMillis.flatMap(Ref.make))
              _        <- ZStream.fromZIO(/.offer(^ -> key -> ((promise -> null, `)(` -> dir, timestamp), (map(dir.ord), Some(Left(())), rate, `][`))))
              cb_fb_in <- ZStream.fromZIO(promise.await)
              if cb_fb_in ne None
              (cbarrier, fiber, input, s) = cb_fb_in.get
              _  <- ZStream.fromZIO((value: UIO[S]).map(new `()`(_)).flatMap(input.set(_) *> cbarrier.await.exit *> fiber.join *> `[]`.set(s)))
            yield
              ()

        /**
          * variable output prefix w/ pace
          */
        def apply[S: ClassTag](_2: 2)(rate: Rate, pace: Duration, value: => Task[S])(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)
                                     (using %, /)
                                     (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          apply[S](1)(rate, value)(key, `)(`)(dir).tap(_ => ZIO.sleep(pace))

        /**
          * variable output prefix w/ code
          */
        def apply[S: ClassTag, T](_3: 3)(rate: Rate, value: => Task[S])(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])
                                        (using %, /)
                                        (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          apply[S](1)(rate, value)(key, `)(`)(dir).tap(_ => exec(code))

        /**
          * variable output prefix w/ pace w/ code
          */
        def apply[S: ClassTag, T](_4: 4)(rate: Rate, pace: Duration, value: => Task[S])(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: => Task[T])
                                        (using %, /)
                                        (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          apply[S, T](3)(rate, value)(key, `)(`)(dir)(code).tap(_ => ZIO.sleep(pace))

      /**
        * input prefix
        */
      def apply(rate: Rate)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)
               (using % : %, / : /)
               (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                         ^ : String, `[]`: FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
        for
          _        <- ZStream.fromZIO(exclude(key))
          promise  <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]])
          `)(`     <- ZStream.fromZIO(`)(`.get)
          `][`     <- ZStream.fromZIO(`[]`.get)
          result   <- ZStream.fromZIO(Ref.make[`()`](null))
          timestamp <- ZStream.fromZIO(currentTimeMillis.flatMap(Ref.make))
          _        <- ZStream.fromZIO(/.offer(^ -> key -> ((promise -> null, `)(` -> dir, timestamp), (map(dir.ord), Some(Right(result)), rate, `][`))))
          cb_fb_in <- ZStream.fromZIO(promise.await)
          if cb_fb_in ne None
          (cbarrier, fiber, _, s) = cb_fb_in.get
          it <- ZStream.fromZIO(cbarrier.await.exit *> fiber.join *> `[]`.set(s) *> result.get)
        yield
          it

      /**
        * input prefix w/ pace
        */
      def apply(rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)
               (using %, /)
               (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
        apply(rate)(key, `)(`)(dir).tap(_ => ZIO.sleep(pace))

      /**
        * input prefix w/ code
        */
      def apply[T](rate: Rate)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: T => Task[T])
                  (using %, /)
                  (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
        apply(rate)(key, `)(`)(dir).map(_.`()`[T]).mapZIO((code andThen exec)(_).map(new `()`(_)))

      /**
        * input prefix w/ pace w/ code
        */
      def apply[T](rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(dir: `π-$`)(code: T => Task[T])
                  (using %, /)
                  (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, `()`] =
        apply[T](rate)(key, `)(`)(dir)(code).tap(_ => ZIO.sleep(pace))

    object ζ:

      object `(!)`:

        object `(+)`:

          private def apply(rate: Rate)(key: String, `)(`: FiberRef[`)(`])(cap: `π-ζ`)(sleep: UIO[Unit])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                           (using % : %, / : /, \ : \)
                           (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                                     ^ : String, `[]`: FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
            for
              discard  <- if ! then ZStream.fromZIO(exclude(key)) *> ZStream.succeed(false)
                          else ZStream.fromZIO(?.await)
              _        <- if discard then ZStream.fromZIO(-.await.exit) else ZStream.unit
              if !discard
              promise  <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]])
              continue <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]].flatMap(Ref.make))
              _        <- if ! then ZStream.unit
                          else ZStream.fromZIO(promise.succeed(None))
              enabled  <- ZStream.fromZIO(promise.isDone.negate.flatMap(Ref.make))
              `)(`     <- ZStream.fromZIO(`)(`.get)
              `][`     <- ZStream.fromZIO(`[]`.get)
              polarity  = cap == `π-enter` || cap == `π-exit` || cap == `π-merge+`
              timestamp <- ZStream.fromZIO(currentTimeMillis.flatMap(Ref.make))
              _        <- ZStream.fromZIO(/.offer(^ -> key -> ((promise -> continue, `)(` -> cap, timestamp), (map(cap.ord), Some(if polarity then Right(null) else Left(())), rate, `][`))))
              cb_fb_in <- ZStream.fromZIO(promise.await)
              discard  <- if ! then ZStream.fromZIO(?.succeed(cb_fb_in eq None) *> ?.await)
                          else ZStream.succeed(false)
              _        <- if discard then ZStream.fromZIO(-.await.exit) else ZStream.unit
              if !discard
              timeset   = currentTimeMillis.flatMap(timestamp.set)
              sr <- ZStream.fromZIO(Ref.make(false))
              _  <- ZStream.fromZIOOption {
                for
                  _        <- +.acquire.unlessZIO(enabled.get)
                  _        <- timeset.unlessZIO(enabled.get)
                  _        <- \{
                    *.get.flatMap { s =>
                      %.update { m =>
                        val it = m(^ + key).asInstanceOf[(Boolean, +)]._2
                        if s eq null
                        then
                          m + (^ + key -> (true, it))
                        else
                          m + (^ + key -> (true, it.copy(_2 = it._2.copy(_4 = s))))
                      }
                    }
                  }.unlessZIO(enabled.get)
                  cb_fb_in <- continue.get.flatMap(_.await)
                  _        <- Promise.make[Nothing, Option[<>]].flatMap(continue.set)
                  _        <- enabled.set(false)
                  _        <- if cb_fb_in eq None then sr.set(true) *> +.release *> -.await.exit *> ZIO.fail(None)
                              else
                                val (cbarrier, fiber, _, s) = cb_fb_in.get
                                cbarrier.await.exit *> fiber.join *> *.set(s).unless(s.isEmpty) *> `[]`.set(s)
                 yield
                   ()
              }.repeat(Schedule.recurUntilZIO(_ => sr.get))
              _  <- ZStream.fromZIO(sleep)
              _  <- ZStream.fromZIO(+.release)
            yield
              ()

          /**
            * modulo replication capability guard
            */
          def apply(rate: Rate)(key: String, `)(`: FiberRef[`)(`])(cap: `π-ζ`)(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                   (using %, /, \)
                   (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
            this(rate)(key, `)(`)(cap)(ZIO.unit)(!, ?, -, +, *)

          /**
            * modulo replication capability guard w/ pace
            */
          def apply(rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(cap: `π-ζ`)(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                   (using %, /, \)
                   (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
            this(rate)(key, `)(`)(cap)(ZIO.sleep(pace))(!, ?, -, +, *)

          /**
            * modulo replication capability guard w/ code
            */
          def apply[T](rate: Rate)(key: String, `)(`: FiberRef[`)(`])(cap: `π-ζ`)(code: => Task[T])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                      (using %, /, \)
                      (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
            this(rate)(key, `)(`)(cap)(exec(code).unit)(!, ?, -, +, *)

          /**
            * modulo replication capability guard w/ pace w/ code
            */
          def apply[T](rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(cap: `π-ζ`)(code: => Task[T])(! : Boolean, ? : Promise[Nothing, Boolean], - : CyclicBarrier, + : Semaphore[UIO], * : Ref[`[]`])
                      (using %, /, \)
                      (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
            this(rate)(key, `)(`)(cap)(exec(code).unit *> ZIO.sleep(pace))(!, ?, -, +, *)

        /**
          * replication capability guard
          */
        def apply(rate: Rate)(key: String, `)(`: FiberRef[`)(`])(cap: `π-ζ`)
                 (using % : %, / : /, \ : \)
                 (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                           ^ : String, `[]`: FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          for
            _        <- ZStream.fromZIO(exclude(key))
            promise  <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]])
            continue <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]].flatMap(Ref.make))
            enabled  <- ZStream.fromZIO(Ref.make(true))
            polarity  = cap == `π-enter` || cap == `π-exit` || cap == `π-merge+`
            `)(`     <- ZStream.fromZIO(`)(`.get)
            `][`     <- ZStream.fromZIO(`[]`.get)
            timestamp <- ZStream.fromZIO(currentTimeMillis.flatMap(Ref.make))
            _        <- ZStream.fromZIO(/.offer(^ -> key -> ((promise -> continue, `)(` -> cap, timestamp), (map(cap.ord), Some(if polarity then Right(null) else Left(())), rate, `][`))))
            cb_fb_in <- ZStream.fromZIO(promise.await)
            if cb_fb_in ne None
            timeset   = currentTimeMillis.flatMap(timestamp.set)
            *  <- ZStream.fromZIO(Ref.make(null: `[]`))
            sr <- ZStream.fromZIO(Ref.make(false))
            _  <- ZStream.fromZIOOption {
              for
                _        <- timeset.unlessZIO(enabled.get)
                _        <- \{
                  *.get.flatMap { s =>
                    %.update { m =>
                      val it = m(^ + key).asInstanceOf[(Boolean, +)]._2
                      if s eq null
                      then
                        m + (^ + key -> (true, it))
                      else
                        m + (^ + key -> (true, it.copy(_2 = it._2.copy(_4 = s))))
                    }
                  }
                }.unlessZIO(enabled.get)
                cb_fb_in <- continue.get.flatMap(_.await)
                _        <- Promise.make[Nothing, Option[<>]].flatMap(continue.set)
                _        <- enabled.set(false)
                _        <- if cb_fb_in eq None then sr.set(true) *> ZIO.fail(None)
                            else
                              val (cbarrier, fiber, _, s) = cb_fb_in.get
                              cbarrier.await.exit *> fiber.join *> *.set(s).unless(s.isEmpty) *> `[]`.set(s)
               yield
                 ()
            }.repeat(Schedule.recurUntilZIO(_ => sr.get))
          yield
            ()

        /**
          * replication capability guard w/ pace
          */
        def apply(rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(cap: `π-ζ`)
                 (using %, /, \)
                 (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          apply(rate)(key, `)(`)(cap).tap(_ => ZIO.sleep(pace))

        /**
          * replication capability guard w/ code
          */
        def apply[T](rate: Rate)(key: String, `)(`: FiberRef[`)(`])(cap: `π-ζ`)(code: => Task[T])
                    (using %, /, \)
                    (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          apply(rate)(key, `)(`)(cap).tap(_ => exec(code))

        /**
          * replication capability guard w/ pace w/ code
          */
        def apply[T](rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(cap: `π-ζ`)(code: => Task[T])
                    (using %, /, \)
                    (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
          apply[T](rate)(key, `)(`)(cap)(code).tap(_ => ZIO.sleep(pace))

      /**
        * capability prefix
        */
      def apply(rate: Rate)(key: String, `)(`: FiberRef[`)(`])(cap: `π-ζ`)
               (using % : %, / : /)
               (implicit `π-elvis`: `Π-Map`[String, `Π-Set`[String]],
                         ^ : String, `[]`: FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
        for
          _        <- ZStream.fromZIO(exclude(key))
          promise  <- ZStream.fromZIO(Promise.make[Nothing, Option[<>]])
          polarity  = cap == `π-enter` || cap == `π-exit` || cap == `π-merge+`
          `)(`     <- ZStream.fromZIO(`)(`.get)
          `][`     <- ZStream.fromZIO(`[]`.get)
          timestamp <- ZStream.fromZIO(currentTimeMillis.flatMap(Ref.make))
          _        <- ZStream.fromZIO(/.offer(^ -> key -> ((promise -> null, `)(` -> cap, timestamp), (map(cap.ord), Some(if polarity then Right(null) else Left(())), rate, `][`))))
          cb_fb_in <- ZStream.fromZIO(promise.await)
          if cb_fb_in ne None
          (cbarrier, fiber, _, s) = cb_fb_in.get
          _  <- ZStream.fromZIO(cbarrier.await.exit *> fiber.join *> `[]`.set(s))
        yield
          ()

      /**
        * capability prefix w/ pace
        */
      def apply(rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(cap: `π-ζ`)
               (using %, /)
               (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
        apply(rate)(key, `)(`)(cap).tap(_ => ZIO.sleep(pace))

      /**
        * capability prefix w/ code
        */
      def apply[T](rate: Rate)(key: String, `)(`: FiberRef[`)(`])(cap: `π-ζ`)(code: => Task[T])
                  (using %, /)
                  (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
        apply(rate)(key, `)(`)(cap).tap(_ => exec(code))

      /**
        * capability prefix w/ pace w/ code
        */
      def apply[T](rate: Rate, pace: Duration)(key: String, `)(`: FiberRef[`)(`])(cap: `π-ζ`)(code: => Task[T])
                  (using %, /)
                  (using `Π-Map`[String, `Π-Set`[String]], String, FiberRef[`[]`]): ZStream[Any, Nothing, Unit] =
        apply[T](rate)(key, `)(`)(cap)(code).tap(_ => ZIO.sleep(pace))

    override def toString: String = if name == null then "null" else name.toString

  }


  object `}{`:

    /**
      * Ambients' trees' nodes.
      */
    final case class `}{`(label: Option[String],
                          root: `)*(`,
                          children: Set[`)*(`],
                          siblings: Set[`)*(`])

    object `}{`:
      def apply(`)(`: FiberRef[`)(`], label: Option[String])
               (using `][`: `][`, `1`: TSemaphore): UIO[Unit] =
        for
          key  <- `)(`.get
          uuid <- sΠ.`)(`()
          node  = Set(uuid)
          _    <- `)(`.set(uuid)
          _    <- ( for
                      _ <- `1`.acquire
                      _ <- `][`.update { m =>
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
                  ).commit
        yield
          ()

      /**
        * The label and the snapshot.
        */
      def apply(key: `)(`, snapshot: Boolean = false)
               (using `][`: `][`): USTM[(String, String)] =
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
    type `][` = TRef[Map[`)*(`, `}{`]]

    object `][`:
      def apply(): UIO[(`)(`, `][`, TSemaphore)] =
        for
          uuid <- sΠ.`)(`()
          root  = Set(uuid)
          map   = Map(root -> `}{`(None, null, Set.empty, Set.empty))
          tree <- TRef.make[Map[`)*(`, `}{`]](map).commit
          sem  <- TSemaphore.make(1).commit
        yield
          (uuid, tree, sem)

    object >< :

      @annotation.tailrec
      private def check(node: `)*(`,
                        nodeʹ: `)*(`,
                        dir_cap: `π-$` | `π-ζ`,
                        dir_capʹ: `π-$` | `π-ζ`)
                       (using `][`: `][`): USTM[Boolean] =
        (dir_cap, dir_capʹ) match
          case (`π-local`, `π-local`)   =>
            ZSTM.succeed(node == nodeʹ)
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
                 (using `][`: `][`, `1`: TSemaphore): UIO[Unit] =
          ( for
              _     <- `1`.acquire
              node  <- `][`.get.map(_.keys.find(_.contains(key)).get)
              nodeʹ <- `][`.get.map(_.keys.find(_.contains(keyʹ)).get)
              _     <- check(node, nodeʹ, dir, dirʹ).flatMap(ZSTM.check(_))
            yield
              ()
          ).commit

      object ζ:

        private def remove(node: `)*(`, tree: `}{`)
                          (using `][`: `][`): USTM[Unit] =
          val `}{`(_, root, _, siblings) = tree
          `][`.update { m =>
                        val rtree = m(root)
                        siblings.foldLeft {
                          m + (root -> rtree.copy(children = siblings))
                        } { (m, sibling) =>
                          val tree @ `}{`(_, _, _, siblings) = m(sibling)
                          m + (sibling -> tree.copy(siblings = siblings - node))
                        }
                      }

        private def insert(node: `)*(`, root: `)*(`)
                          (using `][`: `][`): USTM[Unit] =
          for
            _ <- `][`.update { m =>
                               val tree = m(root)
                               tree.children.foldLeft(m) { (m, child) =>
                                 val tree @ `}{`(_, _, _, siblings) = m(child)
                                 m + (child -> tree.copy(siblings = siblings + node))
                               }
                             }
            _ <- `][`.update { m =>
                               val ntree = m(node)
                               val rtree @ `}{`(_, _, children, _) = m(root)
                               m + (root -> rtree.copy(children = children + node))
                                 + (node -> ntree.copy(root = root, siblings = children))
                             }
          yield
            ()

        private def update(temp: `}{`, root: `)*(`, join: `)*(`)
                          (using `][`: `][`): USTM[Unit] =
          `][`.update { m =>
                        val tree @ `}{`(_, _, children, _) = m(temp.root)
                        temp.siblings.foldLeft {
                          m + (temp.root -> tree.copy(children = children - root + join))
                        } { (m, sibling) =>
                          val tree @ `}{`(_, _, _, siblings) = m(sibling)
                          m + (sibling -> tree.copy(siblings = siblings - root + join))
                        }
                      }

        private def merge(tree: `}{`, join: `)*(`)
                         (using `][`: `][`): USTM[Unit] =
          for
            _ <- `][`.update { tree.children.foldLeft(_) { (m, node) =>
                                val tree = m(node)
                                m + (node -> tree.copy(root = join))
                               }
                             }
            _ <- `][`.update { m =>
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
                         (using `][`: `][`): USTM[Unit] =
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
                _    <- `][`.update { _ - node - nodeʹ + (join -> temp) }
                _    <- update(temp, node, join)
                _    <- merge(tree, join)
              yield
                ()

            case _ =>
              apply(nodeʹ, node, capʹ, cap)

        def apply(key: `)(`, cap: `π-ζ`, keyʹ: `)(`, capʹ: `π-ζ`)
                 (using `][`: `][`, `1`: TSemaphore): UIO[Unit] =
          ( for
              _     <- `1`.acquire
              node  <- `][`.get.map(_.keys.find(_.contains(key)).get)
              nodeʹ <- `][`.get.map(_.keys.find(_.contains(keyʹ)).get)
              _     <- check(node, nodeʹ, cap, capʹ).flatMap(ZSTM.check(_))
              _     <- this(node, nodeʹ, cap, capʹ)
            yield
              ()
          ).commit
