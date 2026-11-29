package org.llm4s.vectorstore

import org.llm4s.security.Secret
import org.scalatest.EitherValues
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PgKeywordIndexConfigSpec extends AnyFlatSpec with Matchers with EitherValues {

  "PgKeywordIndex.Config.fromJdbc" should "parse a simple PostgreSQL JDBC URL" in {
    val config = PgKeywordIndex.Config.fromJdbc("jdbc:postgresql://db.example:5433/app", "user", Secret("pw")).value
    config.host shouldBe "db.example"
    config.port shouldBe 5433
    config.database shouldBe "app"
  }

  it should "reject URLs it cannot represent instead of using localhost" in {
    val unsupported = Seq(
      "jdbc:postgresql://db1,db2/app",
      "jdbc:postgresql://[::1]:5432/app",
      "jdbc:postgresql:///app"
    )
    unsupported.foreach { url =>
      val result = PgKeywordIndex.Config.fromJdbc(url, "user", Secret("pw"))
      result.isLeft shouldBe true
      result.left.value.message should not include "localhost"
    }
  }

  it should "reject an out-of-range port without echoing credentials" in {
    val result = PgKeywordIndex.Config.fromJdbc("jdbc:postgresql://db:99999999999/app?password=secret", "user", Secret("pw"))
    result.left.value.message should include("port")
    result.left.value.message should not include "secret"
  }
}
