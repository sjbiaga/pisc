import sbt._

object Dependencies {
  lazy val breeze = "org.scalanlp" %% "breeze" % "2.1.0"
  lazy val scaffeine = "com.github.blemale" %% "scaffeine" % "5.3.0"
  lazy val ip4s = "com.comcast" %% "ip4s-core" % "3.8.0"
  lazy val catseffect = "org.typelevel" %% "cats-effect" % "3.7.1"
  lazy val akka = "com.typesafe.akka" %% "akka-actor-typed" % "2.10.24"
  lazy val pekko = "org.apache.pekko" %% "pekko-actor-typed" % "1.7.1"
  lazy val fs2 = "co.fs2" %% "fs2-core" % "3.16.0"
  lazy val zc = "dev.zio" %% "zio-concurrent" % "2.1.27"
  lazy val zh = "dev.zio" %% "zio-http" % "3.12.0"
  lazy val zs = "dev.zio" %% "zio-streams" % "2.1.27"
  lazy val zic = "dev.zio" %% "zio-interop-cats" % "23.1.0.15"
  lazy val parsercombinators = "org.scala-lang.modules" %% "scala-parser-combinators" % "2.4.0"
  lazy val scalameta = "org.scalameta" %% "scalameta" % "4.17.4"
  lazy val kafka = "org.apache.kafka" % "kafka-clients" % "4.4.0"
  lazy val avro = "org.apache.avro" % "avro" % "1.12.2"
  lazy val avroʹ = "io.confluent" % "kafka-avro-serializer" % "8.4.1" exclude ("org.apache.kafka", "kafka-clients")
  lazy val rabbitmq = "com.rabbitmq" % "amqp-client" % "5.38.0"
  lazy val amazonsqs = "software.amazon.awssdk" % "sqs" % "2.59.15"
  lazy val circe = "io.circe" %% "circe-generic" % "0.14.17"
  lazy val fs2circe = "org.gnieh" %% "fs2-data-json-circe" % "1.15.0"
  lazy val elastic4s = Seq("nl.gn0s1s" %% "elastic4s-client-sttp4",
                           "nl.gn0s1s" %% "elastic4s-json-circe"
                       ).map(_ % "9.5.0")
  lazy val http4s = Seq("org.http4s" %% "http4s-circe",
                        "org.http4s" %% "http4s-dsl",
                        "org.http4s" %% "http4s-ember-client",
                        "org.http4s" %% "http4s-ember-server"
                    ).map(_ % "0.23.39")
  lazy val munit = "org.scalameta" %% "munit" % "1.3.6"
}
