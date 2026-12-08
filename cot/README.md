BioAmbients in SCala aka BASC ala RISC
======================================


Program
-------


Apps (examples)
---------------

The `examples` folder *must* have three sub-folders:

    ./examples/
       basc/
       in/
       out/

The root project folder `cot` contains eight files: `dump.scala`, `loop.scala`, `stats.scala`,
`traces.scala`, `http4s.scala`, `ba.scala`, `bam.scala`, and `main.scala.in`.

!!!Warning: do not delete them!!!

One can edit'em, though they're ready to generate a main `App`.

To get and run the examples, one can `source` the functions from `bin/ba.sh`.

To run an example, `cd` to `examples` and execute:

    ./examples $ ba -cot ex.scala

To get the final source file `ex.scala` (from `out/ex.scala.out`), run:

    ./examples $ baio -cot ex

To get the intermediary `in/ex.scala.in` file, execute the `bain` command in the `sbt` shell:

    sbt:BioAmbients2Scala> bain -cot ex

where `example/basc/ex.basc` contains the stochastic π-calculus source (equations binding
agents to process expressions).

Note that [Scala Cli](https://scala-cli.virtuslab.org/) must be installed.
