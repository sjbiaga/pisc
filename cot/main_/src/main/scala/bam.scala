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

package sΠ:

  import _root_.scala.concurrent.duration.FiniteDuration

  import _root_.scala.reflect.{ ClassTag, classTag }

  import _root_.scala.quoted.{ Expr, Type, Quotes }

  import _root_.cats.syntax.applicative.*
  import _root_.cats.syntax.flatMap.*
  import _root_.cats.syntax.functor.*

  import _root_.cats.{ Applicative, Defer, Monad }
  import _root_.cats.data.OptionT
  import _root_.cats.effect.{ Deferred, Ref, Temporal }
  import _root_.cats.effect.std.{ CyclicBarrier, Semaphore, UUIDGen }
  import _root_.cats.effect.syntax.spawn.*

  import `Π-loop`.{ <>, +, %, /, \ }
  import `Π-stats`.Rate

  import `π-$`.*, `π-ζ`.*


  trait Macros[F[_]: Defer: Temporal: UUIDGen] { this: `()`[F] =>

    import Macros.*

    // MODULO REPLICATION ///////////////////////////////////////////////// π //

    /////////////////////////////////////////////////////////////////// BOUND //

    /**
      * modulo replication bound output guard
      */
    protected inline def output(_nu: "ν")(_f: false)(inline parallelism: Int, inline rate: Rate)(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`], inline dir: `π-$`)(inline body: `Π-Function1`[F])
                                                    (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                                    (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ `(ν)`.outputCode('{ map(dir.ord) })('parallelism, 'rate)('key, '{`)(`}, 'dir)('body)('{ OptionT.unit })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[Defer[F]] }, '{ summon[UUIDGen[F]] }) }

    /**
      * modulo replication bound output guard w/ pace
      */
    protected inline def output(_nu: "ν")(_f: false)(inline pace: FiniteDuration, inline parallelism: Int, inline rate: Rate)(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`], inline dir: `π-$`)(inline body: `Π-Function1`[F])
                                                    (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                                    (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ `(ν)`.outputCode('{ map(dir.ord) })('parallelism, 'rate)('key, '{`)(`}, 'dir)('body)('{ OptionT.sleep(pace) })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[Defer[F]] }, '{ summon[UUIDGen[F]] }) }

    /**
      * modulo replication bound output guard w/ code
      */
    protected inline def output(_nu: "ν")(_t: true)(inline parallelism: Int, inline rate: Rate)(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`], inline dir: `π-$`)(inline code: => OptionT[F, Any])(inline body: `Π-Function1`[F])
                                                   (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                                   (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ `(ν)`.outputCode('{ map(dir.ord) })('parallelism, 'rate)('key, '{`)(`}, 'dir)('body)('{ code.void })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[Defer[F]] }, '{ summon[UUIDGen[F]] }) }

    /**
      * modulo replication bound output guard w/ pace w/ code
      */
    protected inline def output(_nu: "ν")(_t: true)(inline pace: FiniteDuration, inline parallelism: Int, inline rate: Rate)(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`], inline dir: `π-$`)(inline code: => OptionT[F, Any])(inline body: `Π-Function1`[F])
                                                   (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                                   (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ `(ν)`.outputCode('{ map(dir.ord) })('parallelism, 'rate)('key, '{`)(`}, 'dir)('body)('{ code >> OptionT.sleep(pace) })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[Defer[F]] }, '{ summon[UUIDGen[F]] }) }

    //////////////////////////////////////////////////////////////// CONSTANT //

    /**
      * modulo constant replication output guard
      */
    protected inline def output(_f: false)(inline parallelism: Int, inline rate: Rate, inline value: `()`[F])(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`], inline dir: `π-$`)(inline body: `Π-Function0`[F])
                                          (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                          (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ outputCode('{ map(dir.ord) })('parallelism, 'rate, 'value)('key, '{`)(`}, 'dir)('body)('{ OptionT.unit })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[UUIDGen[F]] }) }

    /**
      * modulo constant replication output guard w/ pace
      */
    protected inline def output(_f: false)(inline pace: FiniteDuration, inline parallelism: Int, inline rate: Rate, inline value: `()`[F])(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`], inline dir: `π-$`)(inline body: `Π-Function0`[F])
                                          (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                          (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ outputCode('{ map(dir.ord) })('parallelism, 'rate, 'value)('key, '{`)(`}, 'dir)('body)('{ OptionT.sleep(pace) })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[UUIDGen[F]] }) }

    /**
      * modulo constant replication output guard w/ code
      */
    protected inline def output(_t: true)(inline parallelism: Int, inline rate: Rate, inline value: `()`[F])(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`], inline dir: `π-$`)(inline code: => OptionT[F, Any])(inline body: `Π-Function0`[F])
                                         (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                         (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ outputCode('{ map(dir.ord) })('parallelism, 'rate, 'value)('key, '{`)(`}, 'dir)('body)('{ code.void })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[UUIDGen[F]] }) }

    /**
      * modulo constant replication output guard w/ pace w/ code
      */
    protected inline def output(_t: true)(inline pace: FiniteDuration, inline parallelism: Int, inline rate: Rate, inline value: `()`[F])(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`], inline dir: `π-$`)(inline code: => OptionT[F, Any])(inline body: `Π-Function0`[F])
                                         (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                         (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ outputCode('{ map(dir.ord) })('parallelism, 'rate, 'value)('key, '{`)(`}, 'dir)('body)('{ code >> OptionT.sleep(pace) })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[UUIDGen[F]] }) }

    //////////////////////////////////////////////////////////////// VARIABLE //

    /**
      * modulo variable replication output guard
      */
    protected inline def output[S](_s: "*")(_f: false)(inline parallelism: Int, inline rate: Rate, inline value: => OptionT[F, S])(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`], inline dir: `π-$`)(inline body: `Π-Function0`[F])
                                                      (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                                      (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ `(*)`.outputCode('{ map(dir.ord) })('parallelism, 'rate, '{ () => value })('key, '{`)(`}, 'dir)('body)('{ OptionT.unit })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[Defer[F]] }, '{ summon[UUIDGen[F]] }) }

    /**
      * modulo variable replication output guard w/ pace
      */
    protected inline def output[S](_s: "*")(_f: false)(inline pace: FiniteDuration, inline parallelism: Int, inline rate: Rate, inline value: => OptionT[F, S])(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`], inline dir: `π-$`)(inline body: `Π-Function0`[F])
                                                      (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                                      (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ `(*)`.outputCode('{ map(dir.ord) })('parallelism, 'rate, '{ () => value })('key, '{`)(`}, 'dir)('body)('{ OptionT.sleep(pace) })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[Defer[F]] }, '{ summon[UUIDGen[F]] }) }

    /**
      * modulo variable replication output guard w/ code
      */
    protected inline def output[S](_s: "*")(_t: true)(inline parallelism: Int, inline rate: Rate, inline value: => OptionT[F, S])(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`], inline dir: `π-$`)(inline code: => OptionT[F, Any])(inline body: `Π-Function0`[F])
                                                     (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                                     (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ `(*)`.outputCode('{ map(dir.ord) })('parallelism, 'rate, '{ () => value })('key, '{`)(`}, 'dir)('body)('{ code.void })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[Defer[F]] }, '{ summon[UUIDGen[F]] }) }

    /**
      * modulo variable replication output guard w/ pace w/ code
      */
    protected inline def output[S](_s: "*")(_t: true)(inline pace: FiniteDuration, inline parallelism: Int, inline rate: Rate, inline value: => OptionT[F, S])(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`], inline dir: `π-$`)(inline code: => OptionT[F, Any])(inline body: `Π-Function0`[F])
                                                     (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                                     (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ `(*)`.outputCode('{ map(dir.ord) })('parallelism, 'rate, '{ () => value })('key, '{`)(`}, 'dir)('body)('{ code >> OptionT.sleep(pace) })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[Defer[F]] }, '{ summon[UUIDGen[F]] }) }

    /////////////////////////////////////////////////////////////////// INPUT //

    /**
      * modulo replication input guard
      */
    protected inline def input(_f: false)(inline parallelism: Int, inline rate: Rate)(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`], inline dir: `π-$`)(inline body: `Π-Function1`[F])
                                          (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                          (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ inputCode('{ map(dir.ord) })('parallelism, 'rate)('key, '{`)(`}, 'dir)('body)('{ OptionT.unit })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[UUIDGen[F]] }) }

    /**
      * modulo replication input guard w/ pace
      */
    protected inline def input(_f: false)(inline pace: FiniteDuration, inline parallelism: Int, inline rate: Rate)(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`], inline dir: `π-$`)(inline body: `Π-Function1`[F])
                                          (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                          (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ inputCode('{ map(dir.ord) })('parallelism, 'rate)('key, '{`)(`}, 'dir)('body)('{ OptionT.sleep(pace) })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[UUIDGen[F]] }) }

    /**
      * modulo replication input guard w/ code
      */
    protected inline def input[T: ClassTag](_t: true)(inline parallelism: Int, inline rate: Rate)(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`], inline dir: `π-$`)(inline code: T => OptionT[F, Any])(inline body: `Π-Function1`[F])
                                                     (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                                     (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ inputCode('{ map(dir.ord) })('parallelism, 'rate)('key, '{`)(`}, 'dir)('code)('body)('{ OptionT.unit })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[Defer[F]] }, '{ summon[UUIDGen[F]] }, '{ classTag[T] }) }

    /**
      * modulo replication input guard w/ pace w/ code
      */
    protected inline def input[T: ClassTag](_t: true)(inline pace: FiniteDuration, inline parallelism: Int, inline rate: Rate)(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`], inline dir: `π-$`)(inline code: T => OptionT[F, Any])(inline body: `Π-Function1`[F])
                                                     (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                                     (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ inputCode('{ map(dir.ord) })('parallelism, 'rate)('key, '{`)(`}, 'dir)('code)('body)('{ OptionT.sleep(pace) })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[Defer[F]] }, '{ summon[UUIDGen[F]] }, '{ classTag[T] }) }

    // π ///////////////////////////////////////////////// modulo replication //

    // MODULO REPLICATION ///////////////////////////////////////////////// ζ //

    /**
      * modulo capability replication guard
      */
    protected inline def capability(_f: false)(inline parallelism: Int, inline rate: Rate)(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`], inline cap: `π-ζ`)(inline body: `Π-Function0`[F])
                                               (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                               (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ capabilityCode('{ map(cap.ord) })('parallelism, 'rate)('key, '{`)(`}, 'cap)('body)('{ OptionT.unit })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[UUIDGen[F]] }) }

    /**
      * modulo capability replication guard w/ pace
      */
    protected inline def capability(_f: false)(inline pace: FiniteDuration, inline parallelism: Int, inline rate: Rate)(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`], inline cap: `π-ζ`)(inline body: `Π-Function0`[F])
                                               (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                               (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ capabilityCode('{ map(cap.ord) })('parallelism, 'rate)('key, '{`)(`}, 'cap)('body)('{ OptionT.sleep(pace) })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[UUIDGen[F]] }) }

    /**
      * modulo capability replication guard w/ code
      */
    protected inline def capability(_t: true)(inline parallelism: Int, inline rate: Rate)(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`], inline cap: `π-ζ`)(inline code: => OptionT[F, Any])(inline body: `Π-Function0`[F])
                                             (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                             (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ capabilityCode('{ map(cap.ord) })('parallelism, 'rate)('key, '{`)(`}, 'cap)('body)('{ code.void })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[UUIDGen[F]] }) }

    /**
      * modulo capability replication guard w/ pace w/ code
      */
    protected inline def capability(_t: true)(inline pace: FiniteDuration, inline parallelism: Int, inline rate: Rate)(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`], inline cap: `π-ζ`)(inline code: OptionT[F, Any])(inline body: `Π-Function0`[F])
                                             (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                             (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ capabilityCode('{ map(cap.ord) })('parallelism, 'rate)('key, '{`)(`}, 'cap)('body)('{ code >> OptionT.sleep(pace) })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[UUIDGen[F]] }) }

    // ζ ///////////////////////////////////////////////// modulo replication //

  }


  trait τMacros[F[_]: Temporal: UUIDGen]:

    protected val `None {}`: `{}`[F] = None

    import Macros.τ.*

    /**
      * modulo replication guard
      */
    protected inline def silent(_f: false)(inline parallelism: Int, inline rate: Rate)(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`])(inline body: `Π-Function0`[F])
                                          (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                          (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ silentCode('{`None {}`})('parallelism, 'rate)('key, '{`)(`}, '{`π-τ`})('body)('{ OptionT.unit })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[UUIDGen[F]] }) }

    /**
      * modulo replication guard w/ pace
      */
    protected inline def silent(_f: false)(inline pace: FiniteDuration, inline parallelism: Int, inline rate: Rate)(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`])(inline body: `Π-Function0`[F])
                                          (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                          (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ silentCode('{`None {}`})('parallelism, 'rate)('key, '{`)(`}, '{`π-τ`})('body)('{ OptionT.sleep(pace) })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[UUIDGen[F]] }) }

    /**
      * modulo replication guard w/ code
      */
    protected inline def silent(_t: true)(inline parallelism: Int, inline rate: Rate)(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`])(inline code: => OptionT[F, Any])(inline body: `Π-Function0`[F])
                                         (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                         (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ silentCode('{`None {}`})('parallelism, 'rate)('key, '{`)(`}, '{`π-τ`})('body)('{ code.void })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[UUIDGen[F]] }) }

    /**
      * modulo replication guard w/ pace w/ code
      */
    protected inline def silent(_t: true)(inline pace: FiniteDuration, inline parallelism: Int, inline rate: Rate)(inline key: String, inline `)(`: `Π-FiberLocal`[F, `)(`])(inline code: => OptionT[F, Any])(inline body: `Π-Function0`[F])
                                         (using inline % : %[F], inline / : /[F], inline \ : \[F])
                                         (using inline `π-elvis`: `Π-Map`[String, `Π-Set`[String]], inline ^ : String, inline `[]`: `Π-FiberLocal`[F, `[]`]): OptionT[F, Unit] =
      ${ silentCode('{`None {}`})('parallelism, 'rate)('key, '{`)(`}, '{`π-τ`})('body)('{ code >> OptionT.sleep(pace) })('{%}, '{/}, '{\})('{`π-elvis`}, '{^}, '{`[]`})('{ summon[Temporal[F]] }, '{ summon[UUIDGen[F]] }) }


  object Macros:

    // duplicated method to avoid cyclic dependencies
    private def exclude[F[_]: Applicative](key: String)
                                          (% : %[F])
                                          (`π-elvis`: `Π-Map`[String, `Π-Set`[String]]): F[Unit] =
      `π-exclude`(`π-elvis`(key))(using %).whenA(`π-elvis`.contains(key))

    object τ:

      /**
        * modulo replication guard
        */
      def silentCode[F[_]](ether: Expr[`{}`[F]])
                          (parallelism: Expr[Int], rate: Expr[Rate])(key: Expr[String], `)(`: Expr[`Π-FiberLocal`[F, `)(`]], `π-τ`: Expr[Ordʹ])(body: Expr[`Π-Function0`[F]])
                          (sleep: Expr[OptionT[F, Unit]])
                          (% : Expr[%[F]], / : Expr[/[F]], \ : Expr[\[F]])
                          (`π-elvis`: Expr[`Π-Map`[String, `Π-Set`[String]]], ^ : Expr[String], `[]`: Expr[`Π-FiberLocal`[F, `[]`]])
                          (temporalF: Expr[Temporal[F]], uuidGenF: Expr[UUIDGen[F]])
                          (using Quotes, Type[F]): Expr[OptionT[F, Unit]] =
       '{ given Temporal[F] = $temporalF
          given UUIDGen[F] = $uuidGenF
          for
            moduloCB <- OptionT.liftF(CyclicBarrier[F]($parallelism))
            moduloD  <- OptionT.liftF(Deferred[F, Boolean])
            moduloS  <- OptionT.liftF(Semaphore[F](0))
            moduloR  <- OptionT.liftF(Ref[F].of(null: `[]`))
            unfold    = {
              def unfold(remaining: Int)(^ : String)(^^ : String): OptionT[F, Unit] =
                val first = remaining == $parallelism
                val last = remaining == 1
                val main =
                  for
                    _    <- OptionT.unlessM(if first then Temporal[F].pure(false) else moduloD.get)(Temporal[F].unit)
                    loop <- ( for
                                _        <- OptionT.liftF(exclude($key)(${%})(${`π-elvis`}).whenA(first))
                                continue <- OptionT.liftF(Deferred[F, Option[<>[F]]] >>= Ref[F].of)
                                deferred <- OptionT.liftF(Deferred[F, Option[<>[F]]])
                                _        <- OptionT.liftF(deferred.complete(None).unlessA(first))
                                `)(`     <- OptionT.liftF(${`)(`}.get)
                                `][`     <- OptionT.liftF(${`[]`}.get)
                                timestamp <- OptionT.liftF(Temporal[F].realTime.map(_.toMillis) >>= Ref[F].of[Long])
                                _        <- OptionT.liftF(${/}.offer(^ -> $key -> ((deferred -> continue, `)(` -> ${`π-τ`}, timestamp), ($ether, None, $rate, `][`))))
                                _        <- OptionT.liftF(deferred.get)
                                              .semiflatten
                                              .flatTapNone(moduloD.complete(true).whenA(first))
                                              .orElse(OptionT.unless(first)(null))
                                _        <- OptionT.liftF(moduloD.complete(false).whenA(first))
                              yield {
                                def loop(enabled: Boolean = first)
                                        (timeset: F[Unit] = Temporal[F].realTime.map(_.toMillis) >>= timestamp.set): OptionT[F, Unit] =
                                  for
                                    _     <- OptionT.liftF(moduloS.acquire.unlessA(enabled))
                                    _     <- OptionT.liftF(timeset)
                                    _     <- OptionT.liftF(
                                      ${\} {
                                        moduloR.get.flatMap { s =>
                                          ${%}.update { m =>
                                            val it = m(^ + $key).asInstanceOf[(Boolean, +[F])]._2
                                            if s eq null
                                            then
                                              m + (^ + $key -> (true, it))
                                            else
                                              m + (^ + $key -> (true, it.copy(_2 = it._2.copy(_4 = s))))
                                          }.unlessA(enabled)
                                        }
                                      }
                                    )
                                    tuple <- OptionT.liftF(continue.get.flatMap(_.get)).semiflatten.flatTapNone(moduloS.release >> moduloCB.await)
                                    _     <- OptionT.liftF(Deferred[F, Option[<>[F]]] >>= continue.set)
                                    (b, f,
                                     _, s) = tuple
                                    _     <- OptionT.liftF(b.await)
                                    _     <- OptionT.liftF(f.join)
                                    _     <- $sleep
                                    _     <- OptionT.liftF(moduloR.set(s).unlessA(s.isEmpty))
                                    _     <- OptionT.liftF(moduloS.release)
                                    _     <- OptionT.liftF(${`[]`}.set(s))
                                    _     <- $body()(using ^^).orElse(OptionT.unit[F])
                                    _     <- loop(false)()
                                  yield ()
                                loop()(Temporal[F].unit)
                              }
                            )
                    _    <- loop
                  yield
                    ()
                if last
                then main
                else main.background.use { _ => OptionT.liftF(UUIDGen.randomString[F]) >>= unfold(remaining - 1)(^^) }
              unfold
            }
            _        <- if $parallelism == 1
                        then unfold($parallelism)(${^})(${^})
                        else OptionT.liftF(UUIDGen.randomString[F]) >>= unfold($parallelism)(${^})
          yield
            ()
        }


    object `(ν)`:

      /**
        * modulo replication bound output guard
        */
      def outputCode[F[_]](ether: Expr[`{}`[F]])
                          (parallelism: Expr[Int], rate: Expr[Rate])(key: Expr[String], `)(`: Expr[`Π-FiberLocal`[F, `)(`]], dir: Expr[`π-$`])(body: Expr[`Π-Function1`[F]])
                          (sleep: Expr[OptionT[F, Unit]])
                          (% : Expr[%[F]], / : Expr[/[F]], \ : Expr[\[F]])
                          (`π-elvis`: Expr[`Π-Map`[String, `Π-Set`[String]]], ^ : Expr[String], `[]`: Expr[`Π-FiberLocal`[F, `[]`]])
                          (temporalF: Expr[Temporal[F]], deferF: Expr[Defer[F]], uuidGenF: Expr[UUIDGen[F]])
                          (using Quotes, Type[F]): Expr[OptionT[F, Unit]] =
       '{ given Temporal[F] = $temporalF
          given Defer[F] = $deferF
          given UUIDGen[F] = $uuidGenF
          for
            moduloCB <- OptionT.liftF(CyclicBarrier[F]($parallelism))
            moduloD  <- OptionT.liftF(Deferred[F, Boolean])
            moduloS  <- OptionT.liftF(Semaphore[F](0))
            moduloR  <- OptionT.liftF(Ref[F].of(null: `[]`))
            unfold    = {
              def unfold(remaining: Int)(^ : String)(^^ : String): OptionT[F, Unit] =
                val first = remaining == $parallelism
                val last = remaining == 1
                val main =
                  for
                    _    <- OptionT.unlessM(if first then Temporal[F].pure(false) else moduloD.get)(Temporal[F].unit)
                    loop <- ( for
                                _        <- OptionT.liftF(exclude($key)(${%})(${`π-elvis`}).whenA(first))
                                continue <- OptionT.liftF(Deferred[F, Option[<>[F]]] >>= Ref[F].of)
                                deferred <- OptionT.liftF(Deferred[F, Option[<>[F]]])
                                _        <- OptionT.liftF(deferred.complete(None).unlessA(first))
                                `)(`     <- OptionT.liftF(${`)(`}.get)
                                `][`     <- OptionT.liftF(${`[]`}.get)
                                timestamp <- OptionT.liftF(Temporal[F].realTime.map(_.toMillis) >>= Ref[F].of[Long])
                                _        <- OptionT.liftF(${/}.offer(^ -> $key -> ((deferred -> continue, `)(` -> $dir, timestamp), ($ether, Some(Left(())), $rate, `][`))))
                                _        <- OptionT.liftF(deferred.get)
                                              .semiflatten
                                              .flatTapNone(moduloD.complete(true).whenA(first))
                                              .orElse(OptionT.unless(first)(null))
                                _        <- OptionT.liftF(moduloD.complete(false).whenA(first))
                              yield {
                                def loop(enabled: Boolean = first)
                                        (timeset: F[Unit] = Temporal[F].realTime.map(_.toMillis) >>= timestamp.set): OptionT[F, Unit] =
                                  for
                                    _     <- OptionT.liftF(moduloS.acquire.unlessA(enabled))
                                    _     <- OptionT.liftF(timeset)
                                    _     <- OptionT.liftF(
                                      ${\} {
                                        moduloR.get.flatMap { s =>
                                          ${%}.update { m =>
                                            val it = m(^ + $key).asInstanceOf[(Boolean, +[F])]._2
                                            if s eq null
                                            then
                                              m + (^ + $key -> (true, it))
                                            else
                                              m + (^ + $key -> (true, it.copy(_2 = it._2.copy(_4 = s))))
                                          }.unlessA(enabled)
                                        }
                                      }
                                    )
                                    tuple <- OptionT.liftF(continue.get.flatMap(_.get)).semiflatten.flatTapNone(moduloS.release >> moduloCB.await)
                                    _     <- OptionT.liftF(Deferred[F, Option[<>[F]]] >>= continue.set)
                                    (b, f,
                                     i, s) = tuple
                                    n     <- ν[F]
                                    _     <- OptionT.liftF(i.set(n))
                                    _     <- OptionT.liftF(b.await)
                                    _     <- OptionT.liftF(f.join)
                                    _     <- $sleep
                                    _     <- OptionT.liftF(moduloR.set(s).unlessA(s.isEmpty))
                                    _     <- OptionT.liftF(moduloS.release)
                                    _     <- OptionT.liftF(${`[]`}.set(s))
                                    _     <- $body(n)(using ^^).orElse(OptionT.unit[F])
                                    _     <- loop(false)()
                                  yield ()
                                loop()(Temporal[F].unit)
                              }
                            )
                    _    <- loop
                  yield
                    ()
                if last
                then main
                else main.background.use { _ => OptionT.liftF(UUIDGen.randomString[F]) >>= unfold(remaining - 1)(^^) }
              unfold
            }
            _        <- if $parallelism == 1
                        then unfold($parallelism)(${^})(${^})
                        else OptionT.liftF(UUIDGen.randomString[F]) >>= unfold($parallelism)(${^})
          yield
            ()
        }

    /**
      * modulo constant replication output guard
      */
    def outputCode[F[_]](ether: Expr[`{}`[F]])
                        (parallelism: Expr[Int], rate: Expr[Rate], value: Expr[`()`[F]])(key: Expr[String], `)(`: Expr[`Π-FiberLocal`[F, `)(`]], dir: Expr[`π-$`])(body: Expr[`Π-Function0`[F]])
                        (sleep: Expr[OptionT[F, Unit]])
                        (% : Expr[%[F]], / : Expr[/[F]], \ : Expr[\[F]])
                        (`π-elvis`: Expr[`Π-Map`[String, `Π-Set`[String]]], ^ : Expr[String], `[]`: Expr[`Π-FiberLocal`[F, `[]`]])
                        (temporalF: Expr[Temporal[F]], uuidGenF: Expr[UUIDGen[F]])
                        (using Quotes, Type[F]): Expr[OptionT[F, Unit]] =
     '{ given Temporal[F] = $temporalF
        given UUIDGen[F] = $uuidGenF
        for
          moduloCB <- OptionT.liftF(CyclicBarrier[F]($parallelism))
          moduloD  <- OptionT.liftF(Deferred[F, Boolean])
          moduloS  <- OptionT.liftF(Semaphore[F](0))
          moduloR  <- OptionT.liftF(Ref[F].of(null: `[]`))
          unfold    = {
            def unfold(remaining: Int)(^ : String)(^^ : String): OptionT[F, Unit] =
              val first = remaining == $parallelism
              val last = remaining == 1
              val main =
                for
                  _    <- OptionT.unlessM(if first then Temporal[F].pure(false) else moduloD.get)(Temporal[F].unit)
                  loop <- ( for
                              _        <- OptionT.liftF(exclude($key)(${%})(${`π-elvis`}).whenA(first))
                              continue <- OptionT.liftF(Deferred[F, Option[<>[F]]] >>= Ref[F].of)
                              deferred <- OptionT.liftF(Deferred[F, Option[<>[F]]])
                              _        <- OptionT.liftF(deferred.complete(None).unlessA(first))
                              `)(`     <- OptionT.liftF(${`)(`}.get)
                              `][`     <- OptionT.liftF(${`[]`}.get)
                              timestamp <- OptionT.liftF(Temporal[F].realTime.map(_.toMillis) >>= Ref[F].of[Long])
                              _        <- OptionT.liftF(${/}.offer(^ -> $key -> ((deferred -> continue, `)(` -> $dir, timestamp), ($ether, Some(Left(())), $rate, `][`))))
                              _        <- OptionT.liftF(deferred.get)
                                            .semiflatten
                                            .flatTapNone(moduloD.complete(true).whenA(first))
                                            .orElse(OptionT.unless(first)(null))
                              _        <- OptionT.liftF(moduloD.complete(false).whenA(first))
                            yield {
                              def loop(enabled: Boolean = first)
                                      (timeset: F[Unit] = Temporal[F].realTime.map(_.toMillis) >>= timestamp.set): OptionT[F, Unit] =
                                for
                                  _     <- OptionT.liftF(moduloS.acquire.unlessA(enabled))
                                  _     <- OptionT.liftF(timeset)
                                  _     <- OptionT.liftF(
                                    ${\} {
                                      moduloR.get.flatMap { s =>
                                        ${%}.update { m =>
                                          val it = m(^ + $key).asInstanceOf[(Boolean, +[F])]._2
                                          if s eq null
                                          then
                                            m + (^ + $key -> (true, it))
                                          else
                                            m + (^ + $key -> (true, it.copy(_2 = it._2.copy(_4 = s))))
                                        }.unlessA(enabled)
                                      }
                                    }
                                  )
                                  tuple <- OptionT.liftF(continue.get.flatMap(_.get)).semiflatten.flatTapNone(moduloS.release >> moduloCB.await)
                                  _     <- OptionT.liftF(Deferred[F, Option[<>[F]]] >>= continue.set)
                                  (b, f,
                                   i, s) = tuple
                                  _     <- OptionT.liftF(i.set($value))
                                  _     <- OptionT.liftF(b.await)
                                  _     <- OptionT.liftF(f.join)
                                  _     <- $sleep
                                  _     <- OptionT.liftF(moduloR.set(s).unlessA(s.isEmpty))
                                  _     <- OptionT.liftF(moduloS.release)
                                  _     <- OptionT.liftF(${`[]`}.set(s))
                                  _     <- $body()(using ^^).orElse(OptionT.unit[F])
                                  _     <- loop(false)()
                                yield ()
                              loop()(Temporal[F].unit)
                            }
                          )
                  _    <- loop
                yield
                  ()
              if last
              then main
              else main.background.use { _ => OptionT.liftF(UUIDGen.randomString[F]) >>= unfold(remaining - 1)(^^) }
            unfold
          }
          _        <- if $parallelism == 1
                      then unfold($parallelism)(${^})(${^})
                      else OptionT.liftF(UUIDGen.randomString[F]) >>= unfold($parallelism)(${^})
        yield
          ()
      }


    object `(*)`:

      /**
        * modulo variable replication output guard
        */
      def outputCode[F[_], S](ether: Expr[`{}`[F]])
                          (parallelism: Expr[Int], rate: Expr[Rate], value: Expr[() => OptionT[F, S]])(key: Expr[String], `)(`: Expr[`Π-FiberLocal`[F, `)(`]], dir: Expr[`π-$`])(body: Expr[`Π-Function0`[F]])
                          (sleep: Expr[OptionT[F, Unit]])
                          (% : Expr[%[F]], / : Expr[/[F]], \ : Expr[\[F]])
                          (`π-elvis`: Expr[`Π-Map`[String, `Π-Set`[String]]], ^ : Expr[String], `[]`: Expr[`Π-FiberLocal`[F, `[]`]])
                          (temporalF: Expr[Temporal[F]], deferF: Expr[Defer[F]], uuidGenF: Expr[UUIDGen[F]])
                          (using Quotes, Type[F], Type[S]): Expr[OptionT[F, Unit]] =
       '{ given Temporal[F] = $temporalF
          given Defer[F] = $deferF
          given UUIDGen[F] = $uuidGenF
          for
            moduloCB <- OptionT.liftF(CyclicBarrier[F]($parallelism))
            moduloD  <- OptionT.liftF(Deferred[F, Boolean])
            moduloS  <- OptionT.liftF(Semaphore[F](0))
            moduloR  <- OptionT.liftF(Ref[F].of(null: `[]`))
            unfold    = {
              def unfold(remaining: Int)(^ : String)(^^ : String): OptionT[F, Unit] =
                val first = remaining == $parallelism
                val last = remaining == 1
                val main =
                  for
                    _    <- OptionT.unlessM(if first then Temporal[F].pure(false) else moduloD.get)(Temporal[F].unit)
                    loop <- ( for
                                _        <- OptionT.liftF(exclude($key)(${%})(${`π-elvis`}).whenA(first))
                                continue <- OptionT.liftF(Deferred[F, Option[<>[F]]] >>= Ref[F].of)
                                deferred <- OptionT.liftF(Deferred[F, Option[<>[F]]])
                                _        <- OptionT.liftF(deferred.complete(None).unlessA(first))
                                `)(`     <- OptionT.liftF(${`)(`}.get)
                                `][`     <- OptionT.liftF(${`[]`}.get)
                                timestamp <- OptionT.liftF(Temporal[F].realTime.map(_.toMillis) >>= Ref[F].of[Long])
                                _        <- OptionT.liftF(${/}.offer(^ -> $key -> ((deferred -> continue, `)(` -> $dir, timestamp), ($ether, Some(Left(())), $rate, `][`))))
                                _        <- OptionT.liftF(deferred.get)
                                              .semiflatten
                                              .flatTapNone(moduloD.complete(true).whenA(first))
                                              .orElse(OptionT.unless(first)(null))
                                _        <- OptionT.liftF(moduloD.complete(false).whenA(first))
                              yield {
                                def loop(enabled: Boolean = first)
                                        (timeset: F[Unit] = Temporal[F].realTime.map(_.toMillis) >>= timestamp.set): OptionT[F, Unit] =
                                  for
                                    _     <- OptionT.liftF(moduloS.acquire.unlessA(enabled))
                                    _     <- OptionT.liftF(timeset)
                                    _     <- OptionT.liftF(
                                      ${\} {
                                        moduloR.get.flatMap { s =>
                                          ${%}.update { m =>
                                            val it = m(^ + $key).asInstanceOf[(Boolean, +[F])]._2
                                            if s eq null
                                            then
                                              m + (^ + $key -> (true, it))
                                            else
                                              m + (^ + $key -> (true, it.copy(_2 = it._2.copy(_4 = s))))
                                          }.unlessA(enabled)
                                        }
                                      }
                                    )
                                    tuple <- OptionT.liftF(continue.get.flatMap(_.get)).semiflatten.flatTapNone(moduloS.release >> moduloCB.await)
                                    _     <- OptionT.liftF(Deferred[F, Option[<>[F]]] >>= continue.set)
                                    (b, f,
                                     i, s) = tuple
                                    _     <- $value().map(new `()`[F](_)).semiflatMap(i.set)
                                    _     <- OptionT.liftF(b.await)
                                    _     <- OptionT.liftF(f.join)
                                    _     <- $sleep
                                    _     <- OptionT.liftF(moduloR.set(s).unlessA(s.isEmpty))
                                    _     <- OptionT.liftF(moduloS.release)
                                    _     <- OptionT.liftF(${`[]`}.set(s))
                                    _     <- $body()(using ^^).orElse(OptionT.unit[F])
                                    _     <- loop(false)()
                                  yield ()
                                loop()(Temporal[F].unit)
                              }
                            )
                    _    <- loop
                  yield
                    ()
                if last
                then main
                else main.background.use { _ => OptionT.liftF(UUIDGen.randomString[F]) >>= unfold(remaining - 1)(^^) }
              unfold
            }
            _        <- if $parallelism == 1
                        then unfold($parallelism)(${^})(${^})
                        else OptionT.liftF(UUIDGen.randomString[F]) >>= unfold($parallelism)(${^})
          yield
            ()
        }


    /**
      * modulo replication input guard
      */
    def inputCode[F[_]](ether: Expr[`{}`[F]])
                       (parallelism: Expr[Int], rate: Expr[Rate])(key: Expr[String], `)(`: Expr[`Π-FiberLocal`[F, `)(`]], dir: Expr[`π-$`])(body: Expr[`Π-Function1`[F]])
                       (sleep: Expr[OptionT[F, Unit]])
                       (% : Expr[%[F]], / : Expr[/[F]], \ : Expr[\[F]])
                       (`π-elvis`: Expr[`Π-Map`[String, `Π-Set`[String]]], ^ : Expr[String], `[]`: Expr[`Π-FiberLocal`[F, `[]`]])
                       (temporalF: Expr[Temporal[F]], uuidGenF: Expr[UUIDGen[F]])
                       (using Quotes, Type[F]): Expr[OptionT[F, Unit]] =
     '{ given Temporal[F] = $temporalF
        given UUIDGen[F] = $uuidGenF
        for
          moduloCB <- OptionT.liftF(CyclicBarrier[F]($parallelism))
          moduloD  <- OptionT.liftF(Deferred[F, Boolean])
          moduloS  <- OptionT.liftF(Semaphore[F](0))
          moduloR  <- OptionT.liftF(Ref[F].of(null: `[]`))
          unfold    = {
            def unfold(remaining: Int)(^ : String)(^^ : String): OptionT[F, Unit] =
              val first = remaining == $parallelism
              val last = remaining == 1
              val main =
                for
                  _    <- OptionT.unlessM(if first then Temporal[F].pure(false) else moduloD.get)(Temporal[F].unit)
                  loop <- ( for
                              _        <- OptionT.liftF(exclude($key)(${%})(${`π-elvis`}).whenA(first))
                              continue <- OptionT.liftF(Deferred[F, Option[<>[F]]] >>= Ref[F].of)
                              deferred <- OptionT.liftF(Deferred[F, Option[<>[F]]])
                              _        <- OptionT.liftF(deferred.complete(None).unlessA(first))
                              result   <- OptionT.liftF(Ref[F].of[`()`[F]](null))
                              `)(`     <- OptionT.liftF(${`)(`}.get)
                              `][`     <- OptionT.liftF(${`[]`}.get)
                              timestamp <- OptionT.liftF(Temporal[F].realTime.map(_.toMillis) >>= Ref[F].of[Long])
                              _        <- OptionT.liftF(${/}.offer(^ -> $key -> ((deferred -> continue, `)(` -> $dir, timestamp), ($ether, Some(Right(result)), $rate, `][`))))
                              _        <- OptionT.liftF(deferred.get)
                                            .semiflatten
                                            .flatTapNone(moduloD.complete(true).whenA(first))
                                            .orElse(OptionT.unless(first)(null))
                              _        <- OptionT.liftF(moduloD.complete(false).whenA(first))
                            yield {
                              def loop(enabled: Boolean = first)
                                      (timeset: F[Unit] = Temporal[F].realTime.map(_.toMillis) >>= timestamp.set): OptionT[F, Unit] =
                                for
                                  _     <- OptionT.liftF(moduloS.acquire.unlessA(enabled))
                                  _     <- OptionT.liftF(timeset)
                                  _     <- OptionT.liftF(
                                    ${\} {
                                      moduloR.get.flatMap { s =>
                                        ${%}.update { m =>
                                          val it = m(^ + $key).asInstanceOf[(Boolean, +[F])]._2
                                          if s eq null
                                          then
                                            m + (^ + $key -> (true, it))
                                          else
                                            m + (^ + $key -> (true, it.copy(_2 = it._2.copy(_4 = s))))
                                        }.unlessA(enabled)
                                      }
                                    }
                                  )
                                  tuple <- OptionT.liftF(continue.get.flatMap(_.get)).semiflatten.flatTapNone(moduloS.release >> moduloCB.await)
                                  _     <- OptionT.liftF(Deferred[F, Option[<>[F]]] >>= continue.set)
                                  (b, f,
                                   i, s) = tuple
                                  _     <- OptionT.liftF(b.await)
                                  _     <- OptionT.liftF(f.join)
                                  n     <- OptionT.liftF(result.get)
                                  _     <- $sleep
                                  _     <- OptionT.liftF(moduloR.set(s).unlessA(s.isEmpty))
                                  _     <- OptionT.liftF(moduloS.release)
                                  _     <- OptionT.liftF(${`[]`}.set(s))
                                  _     <- $body(n)(using ^^).orElse(OptionT.unit[F])
                                  _     <- loop(false)()
                                yield ()
                              loop()(Temporal[F].unit)
                            }
                          )
                  _    <- loop
                yield
                  ()
              if last
              then main
              else main.background.use { _ => OptionT.liftF(UUIDGen.randomString[F]) >>= unfold(remaining - 1)(^^) }
            unfold
          }
          _        <- if $parallelism == 1
                      then unfold($parallelism)(${^})(${^})
                      else OptionT.liftF(UUIDGen.randomString[F]) >>= unfold($parallelism)(${^})
        yield
          ()
      }

    /**
      * modulo replication input guard w/ code
      */
    def inputCode[F[_], T](ether: Expr[`{}`[F]])
                          (parallelism: Expr[Int], rate: Expr[Rate])(key: Expr[String], `)(`: Expr[`Π-FiberLocal`[F, `)(`]], dir: Expr[`π-$`])(code: Expr[T => OptionT[F, Any]])(body: Expr[`Π-Function1`[F]])
                          (sleep: Expr[OptionT[F, Unit]])
                          (% : Expr[%[F]], / : Expr[/[F]], \ : Expr[\[F]])
                          (`π-elvis`: Expr[`Π-Map`[String, `Π-Set`[String]]], ^ : Expr[String], `[]`: Expr[`Π-FiberLocal`[F, `[]`]])
                          (temporalF: Expr[Temporal[F]], deferF: Expr[Defer[F]], uuidGenF: Expr[UUIDGen[F]], classTag: Expr[ClassTag[T]])
                          (using Quotes, Type[F], Type[T]): Expr[OptionT[F, Unit]] =
     '{ given Temporal[F] = $temporalF
        given Defer[F] = $deferF
        given UUIDGen[F] = $uuidGenF
        given ClassTag[T] = $classTag
        for
          moduloCB <- OptionT.liftF(CyclicBarrier[F]($parallelism))
          moduloD  <- OptionT.liftF(Deferred[F, Boolean])
          moduloS  <- OptionT.liftF(Semaphore[F](0))
          moduloR  <- OptionT.liftF(Ref[F].of(null: `[]`))
          unfold    = {
            def unfold(remaining: Int)(^ : String)(^^ : String): OptionT[F, Unit] =
              val first = remaining == $parallelism
              val last = remaining == 1
              val main =
                for
                  _    <- OptionT.unlessM(if first then Temporal[F].pure(false) else moduloD.get)(Temporal[F].unit)
                  loop <- ( for
                              _        <- OptionT.liftF(exclude($key)(${%})(${`π-elvis`}).whenA(first))
                              continue <- OptionT.liftF(Deferred[F, Option[<>[F]]] >>= Ref[F].of)
                              deferred <- OptionT.liftF(Deferred[F, Option[<>[F]]])
                              _        <- OptionT.liftF(deferred.complete(None).unlessA(first))
                              result   <- OptionT.liftF(Ref[F].of[`()`[F]](null))
                              `)(`     <- OptionT.liftF(${`)(`}.get)
                              `][`     <- OptionT.liftF(${`[]`}.get)
                              timestamp <- OptionT.liftF(Temporal[F].realTime.map(_.toMillis) >>= Ref[F].of[Long])
                              _        <- OptionT.liftF(${/}.offer(^ -> $key -> ((deferred -> continue, `)(` -> $dir, timestamp), ($ether, Some(Right(result)), $rate, `][`))))
                              _        <- OptionT.liftF(deferred.get)
                                            .semiflatten
                                            .flatTapNone(moduloD.complete(true).whenA(first))
                                            .orElse(OptionT.unless(first)(null))
                              _        <- OptionT.liftF(moduloD.complete(false).whenA(first))
                            yield {
                              def loop(enabled: Boolean = first)
                                      (timeset: F[Unit] = Temporal[F].realTime.map(_.toMillis) >>= timestamp.set): OptionT[F, Unit] =
                                for
                                  _     <- OptionT.liftF(moduloS.acquire.unlessA(enabled))
                                  _     <- OptionT.liftF(timeset)
                                  _     <- OptionT.liftF(
                                    ${\} {
                                      moduloR.get.flatMap { s =>
                                        ${%}.update { m =>
                                          val it = m(^ + $key).asInstanceOf[(Boolean, +[F])]._2
                                          if s eq null
                                          then
                                            m + (^ + $key -> (true, it))
                                          else
                                            m + (^ + $key -> (true, it.copy(_2 = it._2.copy(_4 = s))))
                                        }.unlessA(enabled)
                                      }
                                    }
                                  )
                                  tuple <- OptionT.liftF(continue.get.flatMap(_.get)).semiflatten.flatTapNone(moduloS.release >> moduloCB.await)
                                  _     <- OptionT.liftF(Deferred[F, Option[<>[F]]] >>= continue.set)
                                  (b, f,
                                   i, s) = tuple
                                  _     <- OptionT.liftF(b.await)
                                  _     <- OptionT.liftF(f.join)
                                  n     <- OptionT.liftF(result.get)
                                             .map(_.name)
                                             .flatMap {
                                               case it @ null => OptionT.pure(it)
                                               case it: T => $code(it)
                                             }.map(new `()`[F](_))
                                  _     <- $sleep
                                  _     <- OptionT.liftF(moduloR.set(s).unlessA(s.isEmpty))
                                  _     <- OptionT.liftF(moduloS.release)
                                  _     <- OptionT.liftF(${`[]`}.set(s))
                                  _     <- $body(n)(using ^^).orElse(OptionT.unit[F])
                                  _     <- loop(false)()
                                yield ()
                              loop()(Temporal[F].unit)
                            }
                          )
                  _    <- loop
                yield
                  ()
              if last
              then main
              else main.background.use { _ => OptionT.liftF(UUIDGen.randomString[F]) >>= unfold(remaining - 1)(^^) }
            unfold
          }
          _        <- if $parallelism == 1
                      then unfold($parallelism)(${^})(${^})
                      else OptionT.liftF(UUIDGen.randomString[F]) >>= unfold($parallelism)(${^})
        yield
          ()
      }

    /**
      * modulo capability replication guard
      */
    def capabilityCode[F[_]](ether: Expr[`{}`[F]])
                            (parallelism: Expr[Int], rate: Expr[Rate])(key: Expr[String], `)(`: Expr[`Π-FiberLocal`[F, `)(`]], cap: Expr[`π-ζ`])(body: Expr[`Π-Function0`[F]])
                            (sleep: Expr[OptionT[F, Unit]])
                            (% : Expr[%[F]], / : Expr[/[F]], \ : Expr[\[F]])
                            (`π-elvis`: Expr[`Π-Map`[String, `Π-Set`[String]]], ^ : Expr[String], `[]`: Expr[`Π-FiberLocal`[F, `[]`]])
                            (temporalF: Expr[Temporal[F]], uuidGenF: Expr[UUIDGen[F]])
                            (using Quotes, Type[F]): Expr[OptionT[F, Unit]] =
     '{ given Temporal[F] = $temporalF
        given UUIDGen[F] = $uuidGenF
        for
          moduloCB <- OptionT.liftF(CyclicBarrier[F]($parallelism))
          moduloD  <- OptionT.liftF(Deferred[F, Boolean])
          moduloS  <- OptionT.liftF(Semaphore[F](0))
          moduloR  <- OptionT.liftF(Ref[F].of(null: `[]`))
          unfold    = {
            def unfold(remaining: Int)(^ : String)(^^ : String): OptionT[F, Unit] =
              val first = remaining == $parallelism
              val last = remaining == 1
              val main =
                for
                  _    <- OptionT.unlessM(if first then Temporal[F].pure(false) else moduloD.get)(Temporal[F].unit)
                  loop <- ( for
                              _        <- OptionT.liftF(exclude($key)(${%})(${`π-elvis`}).whenA(first))
                              continue <- OptionT.liftF(Deferred[F, Option[<>[F]]] >>= Ref[F].of)
                              deferred <- OptionT.liftF(Deferred[F, Option[<>[F]]])
                              _        <- OptionT.liftF(deferred.complete(None).unlessA(first))
                              polarity  = $cap == `π-enter` || $cap == `π-exit` || $cap == `π-merge+`
                              `)(`     <- OptionT.liftF(${`)(`}.get)
                              `][`     <- OptionT.liftF(${`[]`}.get)
                              timestamp <- OptionT.liftF(Temporal[F].realTime.map(_.toMillis) >>= Ref[F].of[Long])
                              _        <- OptionT.liftF(${/}.offer(^ -> $key -> ((deferred -> continue, `)(` -> $cap, timestamp), ($ether, Some(if polarity then Right(null) else Left(())), $rate, `][`))))
                              _        <- OptionT.liftF(deferred.get)
                                            .semiflatten
                                            .flatTapNone(moduloD.complete(true).whenA(first))
                                            .orElse(OptionT.unless(first)(null))
                              _        <- OptionT.liftF(moduloD.complete(false).whenA(first))
                            yield {
                              def loop(enabled: Boolean = first)
                                      (timeset: F[Unit] = Temporal[F].realTime.map(_.toMillis) >>= timestamp.set): OptionT[F, Unit] =
                                for
                                  _     <- OptionT.liftF(moduloS.acquire.unlessA(enabled))
                                  _     <- OptionT.liftF(timeset)
                                  _     <- OptionT.liftF(
                                    ${\} {
                                      moduloR.get.flatMap { s =>
                                        ${%}.update { m =>
                                          val it = m(^ + $key).asInstanceOf[(Boolean, +[F])]._2
                                          if s eq null
                                          then
                                            m + (^ + $key -> (true, it))
                                          else
                                            m + (^ + $key -> (true, it.copy(_2 = it._2.copy(_4 = s))))
                                        }.unlessA(enabled)
                                      }
                                    }
                                  )
                                  tuple <- OptionT.liftF(continue.get.flatMap(_.get)).semiflatten.flatTapNone(moduloS.release >> moduloCB.await)
                                  _     <- OptionT.liftF(Deferred[F, Option[<>[F]]] >>= continue.set)
                                  (b, f,
                                   _, s) = tuple
                                  _     <- OptionT.liftF(b.await)
                                  _     <- OptionT.liftF(f.join)
                                  _     <- $sleep
                                  _     <- OptionT.liftF(moduloR.set(s).unlessA(s.isEmpty))
                                  _     <- OptionT.liftF(moduloS.release)
                                  _     <- OptionT.liftF(${`[]`}.set(s))
                                  _     <- $body()(using ^^).orElse(OptionT.unit[F])
                                  _     <- loop(false)()
                                yield ()
                              loop()(Temporal[F].unit)
                            }
                          )
                  _    <- loop
                yield
                  ()
              if last
              then main
              else main.background.use { _ => OptionT.liftF(UUIDGen.randomString[F]) >>= unfold(remaining - 1)(^^) }
            unfold
          }
          _        <- if $parallelism == 1
                      then unfold($parallelism)(${^})(${^})
                      else OptionT.liftF(UUIDGen.randomString[F]) >>= unfold($parallelism)(${^})
        yield
          ()
      }
