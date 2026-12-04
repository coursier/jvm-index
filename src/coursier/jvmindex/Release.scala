package coursier.jvmindex

import scala.util.control.NonFatal

final case class Release(
  tagName: String,
  prerelease: Boolean,
  description: String = ""
)

object Release {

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
