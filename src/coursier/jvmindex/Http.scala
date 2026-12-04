package coursier.jvmindex

import sttp.client3.*
import sttp.client3.quick.backend
import sttp.model.{Header, HeaderNames, StatusCode, Uri}

import java.time.ZonedDateTime
import java.time.format.DateTimeFormatter
import java.util.concurrent.ThreadLocalRandom

import scala.annotation.tailrec
import scala.concurrent.duration.*
import scala.util.Try

/** HTTP helpers, that retry requests failing because of transient errors
  *
  * Connection errors, 429 (too many requests), and 5xx responses are retried a few times, with an
  * exponential backoff (or after the delay the server asks for via `Retry-After`). Other responses
  * are handled by the callers.
  *
  * Requests and responses are never logged as a whole, so that headers like `Authorization` don't
  * end up in logs.
  */
object Http {

  private def maxAttempts       = 6
  private def maxBackoffSeconds = 120L
  private def maxRetryAfter     = 10.minutes

  def isTransient(code: StatusCode): Boolean =
    code == StatusCode.TooManyRequests || code.isServerError

  /** Delay asked by a `Retry-After` header, either in seconds or as an HTTP date */
  def retryAfter(headers: Seq[Header]): Option[FiniteDuration] =
    headers
      .find(_.is(HeaderNames.RetryAfter))
      .map(_.value.trim)
      .flatMap { value =>
        value.toLongOption.map(_.seconds).orElse {
          Try(ZonedDateTime.parse(value, DateTimeFormatter.RFC_1123_DATE_TIME)).toOption.map {
            date =>
              (date.toInstant.toEpochMilli - System.currentTimeMillis()).max(0L).millis
          }
        }
      }
      .map(_.min(maxRetryAfter))

  private def backoff(attempt: Int): FiniteDuration = {
    val base   = (1L << (attempt - 1).min(16)).min(maxBackoffSeconds).seconds
    val jitter = ThreadLocalRandom.current().nextLong(0L, 1000L).millis
    base + jitter
  }

  /** Sends a request, retrying it on transient errors
    *
    * Returns the last response, that can still have a transient error status code if all attempts
    * failed. Throws if the last attempt failed because of a connection error.
    */
  def send[T](request: Request[T, Any]): Response[T] = {
    val what = s"${request.method} ${request.uri}"

    @tailrec
    def loop(attempt: Int): Response[T] = {
      val respOrError =
        try Right(request.send(backend))
        catch { case e: SttpClientException => Left(e) }
      respOrError match {
        case Right(resp) if !isTransient(resp.code) || attempt >= maxAttempts =>
          resp
        case Left(e) if attempt >= maxAttempts =>
          throw new Exception(s"Error for $what after $attempt attempts", e)
        case other =>
          val delay = other.toOption.flatMap(resp => retryAfter(resp.headers))
            .getOrElse(backoff(attempt))
          val reason = other.fold(_.toString, resp => s"status code ${resp.code}")
          System.err.println(
            s"Warning: got $reason for $what, retrying in ${delay.toSeconds} s " +
              s"(attempt $attempt / $maxAttempts)"
          )
          Thread.sleep(delay.toMillis)
          loop(attempt + 1)
      }
    }

    loop(1)
  }

  /** GETs a URL, failing if the response isn't successful */
  def getString(uri: Uri, headers: Map[String, String] = Map.empty): String = {
    val resp = send(quickRequest.headers(headers).get(uri))
    if (resp.code.isSuccess) resp.body
    else sys.error(s"Got status code ${resp.code} for $uri")
  }

  /** Whether an archive can be downloaded, checked with a HEAD request
    *
    * @param followRedirects
    *   whether to follow redirects; if false, redirections are considered as "not found"
    * @return
    *   true for successful responses, false for redirections (if they're not followed), 403, 404,
    *   and 410 responses. Other responses (like 5xx ones that still fail after a few attempts)
    *   result in an exception being thrown, so that missing entries don't silently disappear from
    *   the index.
    */
  def exists(uri: Uri, followRedirects: Boolean = false): Boolean = {
    val resp = send(
      quickRequest
        .head(uri)
        .followRedirects(followRedirects)
        .response(ignore)
    )
    val code = resp.code
    if (code.isSuccess) true
    else if (code.isRedirect || Set(403, 404, 410).contains(code.code)) false
    else sys.error(s"Unexpected status code $code for HEAD $uri")
  }
}
