package coursier.jvmindex

import sttp.client3.quick._

import scala.annotation.tailrec
import scala.concurrent.duration.*
import scala.util.control.NonFatal

object GitHub {

  private def maxRateLimitWaits = 5
  private def maxRateLimitWait  = 1.hour

  /** Result of a GraphQL query, whose data can be partial if there are errors */
  final case class Result(data: ujson.Value, errors: Seq[ujson.Value]) {
    def errorTypes: Seq[String] =
      errors.map(_.obj.get("type").flatMap(_.strOpt).getOrElse("(unknown)"))
    def errorMessages: String =
      errors
        .map(_.obj.get("message").flatMap(_.strOpt).getOrElse("(no message)"))
        .mkString(", ")
  }

  /** How long to wait before retrying a rate-limited request, if it was rate-limited */
  private def rateLimitWait(
    code: Int,
    headers: Seq[sttp.model.Header],
    body: String,
    errorTypes: Seq[String]
  ): Option[FiniteDuration] = {
    def header(name: String) = headers.find(_.is(name)).map(_.value.trim)
    val rateLimited          =
      errorTypes.contains("RATE_LIMITED") ||
      ((code == 403 || code == 429) &&
      (header("x-ratelimit-remaining").contains("0") ||
      header("retry-after").nonEmpty ||
      body.toLowerCase.contains("rate limit")))
    Option.when(rateLimited) {
      val fromReset = header("x-ratelimit-reset")
        .flatMap(_.toLongOption)
        .map(reset => (reset * 1000L - System.currentTimeMillis()).max(0L).millis + 1.second)
        .filter(_ => header("x-ratelimit-remaining").contains("0"))
      Http.retryAfter(headers)
        .orElse(fromReset)
        .getOrElse(1.minute)
        .min(maxRateLimitWait)
    }
  }

  /** Runs a GraphQL query
    *
    * Values are passed as GraphQL variables, rather than interpolated in the query, so that they
    * don't need to be escaped.
    *
    * Transient errors and rate limits are retried a bounded number of times. Responses are never
    * logged as a whole, as these contain the `Authorization` header with the GitHub token.
    */
  def query(ghToken: String)(query: String, variables: (String, ujson.Value)*): Result = {
    val body = ujson.Obj(
      "query"     -> ujson.Str(query),
      "variables" -> ujson.Obj.from(variables)
    )

    val request = quickRequest
      .headers {
        if (ghToken.isEmpty) Map[String, String]()
        else Map("Authorization" -> s"token $ghToken")
      }
      .body(body.render())
      .post(uri"https://api.github.com/graphql")

    @tailrec
    def loop(rateLimitWaits: Int): Result = {
      val resp = Http.send(request)

      val jsonOpt =
        if (resp.code.isSuccess)
          try Some(ujson.read(resp.body))
          catch { case NonFatal(_) => None }
        else None
      val errors = jsonOpt
        .flatMap(_.objOpt)
        .flatMap(_.get("errors"))
        .flatMap(_.arrOpt)
        .map(_.toSeq)
        .getOrElse(Nil)
      val errorTypes = errors.map(_.obj.get("type").flatMap(_.strOpt).getOrElse(""))

      rateLimitWait(resp.code.code, resp.headers, resp.body, errorTypes) match {
        case Some(delay) if rateLimitWaits < maxRateLimitWaits =>
          System.err.println(
            s"GitHub rate limit exceeded, waiting ${delay.toSeconds} s " +
              s"(${rateLimitWaits + 1} / $maxRateLimitWaits)"
          )
          Thread.sleep(delay.toMillis)
          loop(rateLimitWaits + 1)
        case _ =>
          def fail(reason: String): Nothing =
            throw new Exception(
              s"GitHub GraphQL query failed ($reason, status code ${resp.code}): " +
                resp.body.take(1000)
            )
          jsonOpt match {
            case None if !resp.code.isSuccess => fail("unsuccessful response")
            case None                         => fail("invalid JSON")
            case Some(json)                   =>
              json.obj.get("data") match {
                case Some(data) if !data.isNull => Result(data, errors)
                case _                          => fail("no data in response")
              }
          }
      }
    }

    loop(0)
  }

  /** Runs a GraphQL query about a repository, and returns the `repository` field of its result
    *
    * Returns `ujson.Null` if the repository doesn't exist. Throws on any other error, so that
    * errors (like expired tokens) aren't mistaken for missing repositories.
    *
    * @param q
    *   fields to get from the repository, that can refer to `variables`
    * @param variables
    *   GraphQL variables, as name, type, and value, like `("cursor", "String", ujson.Null)`
    */
  def queryRepo(
    owner: String,
    name: String,
    ghToken: String
  )(
    q: String,
    variables: (String, String, ujson.Value)*
  ): ujson.Value = {
    val allVariables =
      Seq(("owner", "String!", ujson.Str(owner)), ("name", "String!", ujson.Str(name))) ++
        variables
    val declarations = allVariables.map((n, t, _) => s"$$$n: $t").mkString(", ")
    val result       = query(ghToken)(
      s"query($declarations) { repository(owner: $$owner, name: $$name) { $q } }",
      allVariables.map((n, _, v) => n -> v)*
    )
    val repo = result.data.obj.get("repository").getOrElse(ujson.Null)
    if (result.errors.isEmpty)
      repo
    else if (repo.isNull && result.errorTypes.forall(_ == "NOT_FOUND")) {
      System.err.println(s"Repository $owner/$name not found")
      ujson.Null
    }
    else
      throw new Exception(
        s"GitHub GraphQL query about $owner/$name failed: ${result.errorMessages}"
      )
  }

  /** Names of the repositories of a GitHub organization */
  def orgRepositories(org: String, ghToken: String): Seq[String] = {
    def helper(after: Option[String]): Iterator[String] = {
      System.err.println(s"Getting repositories of $org${after.fold("")(" after " + _)} …")
      val result = query(ghToken)(
        """|query($login: String!, $cursor: String) {
           |  organization(login: $login) {
           |    repositories(first: 100, after: $cursor) {
           |      nodes { name }
           |      pageInfo { hasNextPage, endCursor }
           |    }
           |  }
           |}""".stripMargin,
        "login"  -> ujson.Str(org),
        "cursor" -> after.fold(ujson.Null)(ujson.Str(_))
      )
      if (result.errors.nonEmpty)
        throw new Exception(
          s"Error getting the repositories of $org: ${result.errorMessages}"
        )
      val json     = result.data("organization")("repositories")
      val names    = json("nodes").arr.map(_("name").str).toVector
      val pageInfo = json("pageInfo")
      if (pageInfo("hasNextPage").bool)
        names.iterator ++ helper(Some(pageInfo("endCursor").str))
      else
        names.iterator
    }
    helper(None).toVector
  }

  /** Java versions of repositories named after them, like "temurin21-binaries"
    *
    * @param repoNameRegex
    *   regex matching repository names, whose first group is the Java version
    */
  def javaVersionRepositories(
    org: String,
    ghToken: String,
    repoNameRegex: scala.util.matching.Regex
  ): Seq[Int] =
    orgRepositories(org, ghToken)
      .collect {
        case repoNameRegex(version) => version.toInt
      }
      .distinct
      .sorted
}
