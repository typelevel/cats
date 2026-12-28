/*
 * Copyright (c) 2015 Typelevel
 *
 * Permission is hereby granted, free of charge, to any person obtaining a copy of
 * this software and associated documentation files (the "Software"), to deal in
 * the Software without restriction, including without limitation the rights to
 * use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies of
 * the Software, and to permit persons to whom the Software is furnished to do so,
 * subject to the following conditions:
 *
 * The above copyright notice and this permission notice shall be included in all
 * copies or substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS
 * FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR
 * COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER
 * IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
 * CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
 */

package cats.bench

import cats.TraverseFilter
import cats.syntax.all.*
import org.openjdk.jmh.annotations.{Benchmark, Param, Scope, Setup, State}

import scala.collection.immutable.ArraySeq

/**
 * `Option` and `State` are not `StackSafeMonad`s, so these exercise the general `Applicative` code path.
 */
@State(Scope.Benchmark)
class ArraySeqTraverseFilterBench {
  private val F: TraverseFilter[ArraySeq] = TraverseFilter[ArraySeq]

  @Param(Array("10", "100", "1000", "10000"))
  var length: Int = _

  var ints: ArraySeq[Int] = _

  @Setup
  def setup(): Unit =
    ints = ArraySeq.untagged.tabulate(length)(identity)

  @Benchmark
  def traverseFilterOption: Option[ArraySeq[Int]] =
    F.traverseFilter(ints)(i => Option(if ((i & 1) == 0) Some(i) else None))

  @Benchmark
  def filterAOption: Option[ArraySeq[Int]] =
    F.filterA(ints)(i => Option((i & 1) == 0))

  @Benchmark
  def traverseFilterOptionFailFirst: Option[ArraySeq[Int]] =
    F.traverseFilter(ints)(i => if (i == 0) None else Option(Option(i)))

  @Benchmark
  def hashDistinct: ArraySeq[Int] =
    F.hashDistinct(ints)
}
