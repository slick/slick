package slick.test.jdbc

import java.sql.{Connection, Driver, DriverPropertyInfo, SQLException}
import java.util.Properties
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.logging.Logger

import cats.effect.IO
import cats.effect.unsafe.implicits.global

import com.typesafe.config.ConfigFactory
import org.junit.Assert.*
import org.junit.Test
import slick.basic.BasicDatabaseConfig
import slick.cats.Database
import slick.jdbc.{ConnectionPreparer, DataSourceJdbcDataSource, DatabaseConfig, JdbcDataSource}
import slick.jdbc.{H2Profile, JdbcProfile}

class DataSourceTest {
  private def lastConnectionData: (String, Properties) =
    MockDriver.getLast.getOrElse(throw new AssertionError("No connection data recorded"))

  private def withDb[P <: JdbcProfile, A](dc: BasicDatabaseConfig[P])
                                   (f: (dc.profile.backend.Database[IO], Database) => IO[A]): A = {
    val rawDb = dc.profile.backend.makeDatabase[IO](dc).unsafeRunSync()
    val db = Database.fromCore(rawDb)
    try f(rawDb, db).unsafeRunSync()
    finally rawDb.close()
  }
  @Test def testDataSourceJdbcDataSource: Unit = {
    val dc = DatabaseConfig.forConfig[JdbcProfile]("ds1")
    import dc.profile.api.*
    withDb(dc) { (_, db) =>
      db.run(sql"select setting_value from information_schema.settings where setting_name = 'MODE'".as[String].head)
        .map(r => assertEquals("MySQL", r))
    }
  }

  @Test def testDirectDataSource: Unit = {
    val dc = DatabaseConfig.forConfig[JdbcProfile]("ds2")
    import dc.profile.api.*
    withDb(dc) { (_, db) =>
      db.run(sql"select setting_value from information_schema.settings where setting_name = 'MODE'".as[String].head)
        .map(r => assertEquals("PostgreSQL", r))
    }
  }
  @Test def testDatabaseUrlDataSource: Unit = {
    import slick.jdbc.H2Profile.api.actionBasedSQLInterpolation
    MockDriver.reset
    val dc = DatabaseConfig.forProfileConfig(H2Profile, "databaseUrl")
    withDb(dc) { (rawDb, db) =>
      assertEquals(Some(20), rawDb.source.maxConnections)
      try db.run(sqlu"dummy").unsafeRunSync() catch { case _: SQLException => }
      val (url, info) = lastConnectionData
      assertEquals("jdbc:postgresql://host/dbname", url)
      assertEquals("user", info.getProperty("user"))
      assertEquals("pass", info.getProperty("password"))
      assertEquals("bar", info.getProperty("foo"))
      IO.unit
    }
  }

  @Test def testDatabaseUrlDataSourceNoPassword: Unit = {
    import slick.jdbc.H2Profile.api.actionBasedSQLInterpolation
    MockDriver.reset
    val dc = DatabaseConfig.forProfileConfig(H2Profile, "databaseUrlNoPassword")
    withDb(dc) { (rawDb, db) =>
      assertEquals(Some(20), rawDb.source.maxConnections)
      try db.run(sqlu"dummy").unsafeRunSync() catch { case _: SQLException => }
      val (url, info) = lastConnectionData
      assertEquals("jdbc:postgresql://host/dbname", url)
      assertEquals("user", info.getProperty("user"))
      assertEquals(null, info.getProperty("password"))
      assertEquals("bar", info.getProperty("foo"))
      IO.unit
    }
  }

  @Test def testDatabaseUrlDataSourceMySQL: Unit = {
    import slick.jdbc.H2Profile.api.actionBasedSQLInterpolation
    MockDriver.reset
    val dc = DatabaseConfig.forProfileConfig(H2Profile, "databaseUrlMySQL")
    withDb(dc) { (rawDb, db) =>
      assertEquals(Some(20), rawDb.source.maxConnections)
      try db.run(sqlu"dummy").unsafeRunSync() catch { case _: SQLException => }
      val (url, info) = lastConnectionData
      assertEquals("jdbc:mysql://host/dbname?useUnicode=yes&characterEncoding=UTF-8&connectionCollation=utf8_general_ci", url)
      assertEquals("user", info.getProperty("user"))
      assertEquals("pass", info.getProperty("password"))
      assertEquals("bar", info.getProperty("foo"))
      IO.unit
    }
  }

  @Test def testDatabaseUrlDataSourceMySQLNoPassword: Unit = {
    import slick.jdbc.H2Profile.api.actionBasedSQLInterpolation
    MockDriver.reset
    val dc = DatabaseConfig.forProfileConfig(H2Profile, "databaseUrlMySQLNoPassword")
    withDb(dc) { (rawDb, db) =>
      assertEquals(Some(20), rawDb.source.maxConnections)
      try db.run(sqlu"dummy").unsafeRunSync() catch { case _: SQLException => }
      val (url, info) = lastConnectionData
      assertEquals("jdbc:mysql://host/dbname?useUnicode=yes&characterEncoding=UTF-8&connectionCollation=utf8_general_ci", url)
      assertEquals("user", info.getProperty("user"))
      assertEquals(null, info.getProperty("password"))
      assertEquals("bar", info.getProperty("foo"))
      IO.unit
    }
  }

  @Test def testAltDatabaseUrlDataSourceScheme: Unit = {
    import slick.jdbc.H2Profile.api.actionBasedSQLInterpolation
    MockDriver.reset
    val dc = DatabaseConfig.forProfileConfig(H2Profile, "altDatabaseUrl")
    withDb(dc) { (rawDb, db) =>
      assertEquals(Some(20), rawDb.source.maxConnections)
      try db.run(sqlu"dummy").unsafeRunSync() catch { case _: SQLException => }
      val (url, info) = lastConnectionData
      assertEquals("jdbc:postgresql://host/dbname", url)
      assertEquals("user", info.getProperty("user"))
      assertEquals("pass", info.getProperty("password"))
      assertEquals("bar", info.getProperty("foo"))
      IO.unit
    }
  }

  @Test def testMaxConnections: Unit = {
    val dc = DatabaseConfig.forProfileConfig(H2Profile, "databaseUrl", ConfigFactory.parseString(
      """
        |databaseUrl {
        |  dataSourceClass = "slick.jdbc.DatabaseUrlDataSource"
        |  maxConnections = 20
        |  properties {
        |    url = "postgres://user:pass@host/dbname"
        |  }
        |}
        |""".stripMargin
    ))
    withDb(dc) { (rawDb, _) =>
      assertEquals("maxConnections should be respected", Some(20), rawDb.source.maxConnections)
      IO.unit
    }
  }

  @Test def testMaxConnectionsFallbackToNumThreads: Unit = {
    MockDriver.reset
    val dc = DatabaseConfig.forProfileConfig(H2Profile, "databaseUrl", ConfigFactory.parseString(
      """
        |databaseUrl {
        |  dataSourceClass = "slick.jdbc.DatabaseUrlDataSource"
        |  numThreads = 10
        |  properties {
        |    url = "postgres://user:pass@host/dbname"
        |  }
        |}
        |""".stripMargin
    ))
    withDb(dc) { (rawDb, db) =>
      assertEquals("maxConnections should be numThreads", Some(10), rawDb.source.maxConnections)
      val status = db.controlStatus.unsafeRunSync()
      assertEquals("default queueSize should be 1000", 1000L, status.availableAdmissionQueueSlots)
      assertEquals("default maxInflightActions should be 2 * maxConnections", 20L, status.availableInflightSlots)
      IO.unit
    }
  }

  @Test def testMaxConnectionsPreferredOverNumThreads: Unit = {
    MockDriver.reset
    val dc = DatabaseConfig.forProfileConfig(H2Profile, "databaseUrl", ConfigFactory.parseString(
      """
        |databaseUrl {
        |  dataSourceClass = "slick.jdbc.DatabaseUrlDataSource"
        |  maxConnections = 12
        |  numThreads = 10
        |  properties {
        |    url = "postgres://user:pass@host/dbname"
        |  }
        |}
        |""".stripMargin
    ))
    withDb(dc) { (rawDb, db) =>
      assertEquals("maxConnections should take precedence over numThreads", Some(12), rawDb.source.maxConnections)
      val status = db.controlStatus.unsafeRunSync()
      assertEquals("default queueSize should be 1000", 1000L, status.availableAdmissionQueueSlots)
      assertEquals("default maxInflightActions should be 2 * maxConnections", 24L, status.availableInflightSlots)
      IO.unit
    }
  }

  @Test def testInflightAndQueueConfig: Unit = {
    MockDriver.reset
    val dc = DatabaseConfig.forProfileConfig(H2Profile, "databaseUrl", ConfigFactory.parseString(
      """
        |databaseUrl {
        |  dataSourceClass = "slick.jdbc.DatabaseUrlDataSource"
        |  maxConnections = 10
        |  maxInflightActions = 5
        |  queueSize = 42
        |  properties {
        |    url = "postgres://user:pass@host/dbname"
        |  }
        |}
        |""".stripMargin
    ))
    withDb(dc) { (rawDb, db) =>
      assertEquals("maxConnections should be respected", Some(10), rawDb.source.maxConnections)
      val status = db.controlStatus.unsafeRunSync()
      assertEquals("queueSize should be configurable", 42L, status.availableAdmissionQueueSlots)
      assertEquals("maxInflightActions must be at least maxConnections", 10L, status.availableInflightSlots)
      IO.unit
    }
  }
  @Test def testAdmissionAndConnectionTimeoutConfig: Unit = {
    MockDriver.reset
    val dc = DatabaseConfig.forProfileConfig(H2Profile, "databaseUrl", ConfigFactory.parseString(
      """
        |databaseUrl {
        |  dataSourceClass = "slick.jdbc.DatabaseUrlDataSource"
        |  maxConnections = 10
        |  maxInflightActions = 20
        |  queueSize = 42
        |  inflightAdmissionTimeout = 250ms
        |  connectionAcquireTimeout = 500ms
        |  properties {
        |    url = "postgres://user:pass@host/dbname"
        |  }
        |}
        |""".stripMargin
    ))
    withDb(dc) { (_, db) =>
      val status = db.controlStatus.unsafeRunSync()
      assertEquals("queueSize should be configurable", 42L, status.availableAdmissionQueueSlots)
      IO.unit
    }
  }

  @Test def testTimeoutsMustBePositive: Unit = {
    val inflightEx = try {
      val dc = DatabaseConfig.forProfileConfig(H2Profile, "databaseUrl", ConfigFactory.parseString(
        """
          |databaseUrl {
          |  dataSourceClass = "slick.jdbc.DatabaseUrlDataSource"
          |  maxConnections = 10
          |  inflightAdmissionTimeout = 0ms
          |  properties {
          |    url = "postgres://user:pass@host/dbname"
          |  }
          |}
          |""".stripMargin
      ))
      val rawDb = dc.profile.backend.makeDatabase[IO](dc).unsafeRunSync()
      rawDb.close()
      null
    } catch {
      case t: Throwable => t
    }

    assertTrue("zero inflight timeout should be rejected", inflightEx != null)
    assertTrue("must mention positive inflight timeout", inflightEx.getMessage.contains("inflightAdmissionTimeout must be > 0"))

    val connectionEx = try {
      val dc = DatabaseConfig.forProfileConfig(H2Profile, "databaseUrl", ConfigFactory.parseString(
        """
          |databaseUrl {
          |  dataSourceClass = "slick.jdbc.DatabaseUrlDataSource"
          |  maxConnections = 10
          |  connectionAcquireTimeout = 0ms
          |  properties {
          |    url = "postgres://user:pass@host/dbname"
          |  }
          |}
          |""".stripMargin
      ))
      val rawDb = dc.profile.backend.makeDatabase[IO](dc).unsafeRunSync()
      rawDb.close()
      null
    } catch {
      case t: Throwable => t
    }

    assertTrue("zero connection timeout should be rejected", connectionEx != null)
    assertTrue("must mention positive connection timeout", connectionEx.getMessage.contains("connectionAcquireTimeout must be > 0"))
  }
  @Test def testConnectionPoolDisabled: Unit = {
    MockDriver.reset
    val dc = DatabaseConfig.forProfileConfig(H2Profile, "databaseUrl", ConfigFactory.parseString(
      """
        |databaseUrl {
        |  dataSourceClass = "slick.jdbc.DatabaseUrlDataSource"
        |  connectionPool = "disabled"
        |  properties {
        |    url = "postgres://user:pass@host/dbname"
        |  }
        |}
        |
      """.stripMargin
    ))
    withDb(dc) { (rawDb, _) =>
      assertEquals("maxConnections should be None when not using a pool", None, rawDb.source.maxConnections)
      IO.unit
    }
  }

  @Test def testDataSourceClassUsesClassLoader: Unit = {
    val c = ConfigFactory.parseString(
      """dataSourceClass = "org.h2.jdbcx.JdbcDataSource", properties.url = "jdbc:h2:mem:dataSourceClassLoader"""")
    val classLoader = new RecordingClassLoader(getClass.getClassLoader)
    DataSourceJdbcDataSource.forConfig(c, null, "dataSourceClassLoader", classLoader).close()
    assertTrue(classLoader.requested.contains("org.h2.jdbcx.JdbcDataSource"))
  }

  private def h2DataSource(name: String): org.h2.jdbcx.JdbcDataSource = {
    val ds = new org.h2.jdbcx.JdbcDataSource
    ds.setURL(s"jdbc:h2:mem:$name")
    ds
  }

  @Test def testFailingConnectionPreparerClosesConnection: Unit = {
    val failure = new SQLException("preparer failed")
    var prepared: Connection = null
    val preparer = new ConnectionPreparer(ConfigFactory.empty) {
      override def apply(c: Connection): Unit = {
        prepared = c
        throw failure
      }
    }
    val source = new DataSourceJdbcDataSource(h2DataSource("failingPreparer"), false, None, preparer)
    val thrown = try { source.createConnection(); null } catch { case ex: SQLException => ex }

    assertSame("the preparer's exception should propagate", failure, thrown)
    assertTrue("the connection should be closed", prepared.isClosed)
  }

  /** A source over a single H2 connection that records whether Slick released it. */
  private class SingleConnectionSource(name: String) extends JdbcDataSource {
    val conn: Connection = h2DataSource(name).getConnection
    @volatile var released = false
    def createConnection(): Connection = conn
    def close(): Unit = ()
    val maxConnections: Option[Int] = Some(1)
  }

  private def runSelectOne(source: JdbcDataSource): Unit = {
    import H2Profile.api.actionBasedSQLInterpolation
    val db = H2Profile.backend.makeDatabase[IO](DatabaseConfig.forSource(H2Profile, source)).unsafeRunSync()
    try assertEquals(1, db.run(sql"select 1".as[Int].head).unsafeRunSync())
    finally db.close()
  }

  @Test def testDefaultReleaseConnectionClosesConnection: Unit = {
    val source = new SingleConnectionSource("defaultRelease")
    runSelectOne(source)

    assertTrue("the connection should be closed after its session", source.conn.isClosed)
  }

  @Test def testNoOpReleaseConnectionKeepsConnectionOpen: Unit = {
    val source = new SingleConnectionSource("noOpRelease") {
      override def releaseConnection(conn: Connection): Unit = released = true
    }
    try {
      runSelectOne(source)

      assertTrue("the connection should have been released", source.released)
      assertFalse("the connection should still be open", source.conn.isClosed)
    } finally source.conn.close()
  }
}

/** A class loader that records the names of the classes it is asked to load. */
class RecordingClassLoader(parent: ClassLoader) extends ClassLoader(parent) {
  val requested = new ConcurrentLinkedQueue[String]
  override def loadClass(name: String, resolve: Boolean): Class[?] = {
    requested.add(name)
    super.loadClass(name, resolve)
  }
}

object MockDriver {
  @volatile private var last: Option[(String, Properties)] = None
  def getLast = last
  def reset: Unit = last = None
}

class MockDriver extends Driver {
  def acceptsURL(url: String): Boolean = true
  def jdbcCompliant(): Boolean = false
  def getPropertyInfo(url: String, info: Properties): Array[DriverPropertyInfo] = Array()
  def getMinorVersion: Int = 0
  def getParentLogger: Logger = throw new SQLException("feature not implemented")
  def connect(url: String, info: Properties): Connection = {
    MockDriver.last = Some((url, info))
    throw new SQLException("Connection data has been recorded")
  }
  def getMajorVersion: Int = 0
}
