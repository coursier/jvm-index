package coursier.jvmindex

import java.util.concurrent.ConcurrentLinkedQueue

import scala.jdk.CollectionConverters.*

/** Things that need to be looked at, but that shouldn't prevent the index from being updated
  *
  * Like unrecognized archive names, or release notes whose format changed. These are printed, and
  * written to the file `INDEX_WARNINGS_FILE` points to, that the index update workflow posts on its
  * pull request.
  */
object Warnings {

  private val warnings = new ConcurrentLinkedQueue[String]

  def add(warning: String): Unit = {
    System.err.println(s"Warning: $warning")
    warnings.add(warning)
  }

  /** All the warnings added so far, without duplicates */
  def all: Seq[String] =
    warnings.asScala.toVector.distinct
}
