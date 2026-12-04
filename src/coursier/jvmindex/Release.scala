package coursier.jvmindex

import scala.util.control.NonFatal

final case class Release(
  tagName: String,
  prerelease: Boolean,
  description: String = ""
)

object Release {

  /** Key to sort release tags by version
    *
    * Tags are compared component by component, like jdk-18.0.2+9_openj9-0.33.1 after
    * jdk-18.0.2+9_openj9-0.33.0, or jdk-21.0.10+7.1 after jdk-21.0.10+7 (coursier.version.Version
    * ignores what's after "+" otherwise). Use with `scala.math.Ordering.Implicits.seqOrdering`.
    */
  def tagVersionKey(tagName: String): Seq[coursier.version.Version] =
    tagName.replace('+', '.').split('_').toSeq.map(coursier.version.Version(_))

  def releaseIds(
    ghOrg: String,
    ghProj: String,
    ghToken: String,
    withDescription: Boolean = false,
    pageSize: Int = 100
  ): Iterator[Release] = {
    def helper(before: Option[String]): Iterator[Release] = {
      System.err.println(s"Getting releases of $ghOrg/$ghProj${before.fold("")(" before " + _)} …")
      val resp = GitHub.queryRepo(ghOrg, ghProj, ghToken)(
        s"""|releases(
            |  before: $$cursor
            |  orderBy: {field: CREATED_AT, direction: DESC}
            |  last: $$pageSize
            |) {
            |  nodes { tagName isPrerelease${if (withDescription) " description" else ""} }
            |  pageInfo { hasPreviousPage, startCursor }
            |}""".stripMargin,
        ("cursor", "String", before.fold(ujson.Null)(ujson.Str(_))),
        ("pageSize", "Int!", ujson.Num(pageSize))
      )

      if (resp.isNull)
        Iterator.empty
      else {
        val json = resp("releases")
        val res  =
          try json("nodes").arr.map { obj =>
              Release(
                obj("tagName").str,
                obj("isPrerelease").bool,
                obj.obj.get("description").flatMap(_.strOpt).getOrElse("")
              )
            }
          catch {
            case NonFatal(e) =>
              System.err.println(json)
              throw e
          }

        val pageInfo = json("pageInfo")
        if (pageInfo("hasPreviousPage").bool)
          res.iterator ++ helper(Some(pageInfo("startCursor").str))
        else
          res.iterator
      }
    }

    helper(None)
  }

}
