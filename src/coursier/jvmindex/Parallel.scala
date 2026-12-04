package coursier.jvmindex

import java.util.concurrent.{ExecutorService, Executors, ThreadFactory}
import java.util.concurrent.atomic.AtomicInteger

import scala.concurrent.{Await, ExecutionContext, Future}
import scala.concurrent.duration.Duration

object Parallel {

  /** Thread pool with daemon threads, so that these don't keep the JVM alive */
  def pool(name: String, threads: Int): ExecutorService = {
    val count                  = new AtomicInteger
    val factory: ThreadFactory = { runnable =>
      val thread = new Thread(runnable, s"$name-${count.incrementAndGet()}")
      thread.setDaemon(true)
      thread
    }
    Executors.newFixedThreadPool(threads, factory)
  }

  /** Runs `f` with an execution context backed by a thread pool, shut down afterwards
    *
    * The thread pool is shut down with `shutdownNow`, so that if `f` throws, like when one of the
    * futures it waits for fails, the other tasks are interrupted, rather than running until
    * completion.
    */
  def withPool[T](name: String, threads: Int)(f: ExecutionContext => T): T = {
    val pool0 = pool(name, threads)
    try f(ExecutionContext.fromExecutorService(pool0))
    finally pool0.shutdownNow()
  }

  /** Applies `f` to `items` concurrently, with at most `threads` items processed at once */
  def map[A, B](items: Seq[A], name: String, threads: Int)(f: A => B): Seq[B] =
    withPool(name, threads) { ec =>
      given ExecutionContext = ec
      items
        .map(item => Future(f(item)))
        .map(Await.result(_, Duration.Inf))
    }
}
