package slick.test.jdbc.hikaricp

import cats.effect.{IO, Resource}
import com.zaxxer.hikari.{HikariConfig, HikariDataSource}
import munit.CatsEffectSuite

import slick.cats.Database
import slick.jdbc.{DatabaseConfig, H2Profile}
import slick.jdbc.H2Profile.api.*

class AutoCommitOffPoolTest extends CatsEffectSuite {

  test("transactionally commits on an application's pool whose connections have auto-commit off") {
    class Items(tag: Tag) extends Table[Int](tag, "ITEMS") {
      def id = column[Int]("ID")
      def * = id
    }
    val items = TableQuery[Items]

    val hconf = new HikariConfig()
    hconf.setJdbcUrl("jdbc:h2:mem:autoCommitOffPool;DB_CLOSE_DELAY=-1")
    hconf.setAutoCommit(false)
    val pool = Resource.fromAutoCloseable(IO(new HikariDataSource(hconf)))

    pool.flatMap(ds => Database.resource(DatabaseConfig.forDataSource(H2Profile, ds))).use { db =>
      for {
        _ <- db.run(items.schema.create)
        _ <- db.run((items += 1).transactionally)
        _ <- db.run(items.result).map(assertEquals(_, Seq(1)))
      } yield ()
    }
  }
}
