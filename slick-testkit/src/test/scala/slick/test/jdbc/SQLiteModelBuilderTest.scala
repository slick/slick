package slick.test.jdbc

import cats.effect.unsafe.implicits.global

import com.typesafe.slick.testkit.util.{DBTest, DBTestObject, JdbcTestDB}
import com.typesafe.slick.testkit.util.StandardTestDBs.SQLiteMem
import org.junit.Assert.*
import org.junit.Test

import slick.ast.ColumnOption
import slick.jdbc.meta.MTable
import slick.model as m

object SQLiteModelBuilderTest extends DBTestObject(SQLiteMem)

/** SQLite ignores the case of column names, so a key may spell a column in a different case than its definition. */
class SQLiteModelBuilderTest(val tdb: JdbcTestDB) extends DBTest {
  import tdb.profile.api.*

  def createModel(ddl: String*): m.Model = {
    val a = DBIO.seq(ddl.map(s => sqlu"#$s")*) >> tdb.profile.createModel(ignoreInvalidDefaults = false)
    db.run(a.withPinnedSession).unsafeRunSync()
  }

  def table(model: m.Model, name: String): m.Table = model.tables.find(_.name.table == name).get

  def primaryKeyColumns(t: m.Table): Option[Seq[String]] = t.primaryKey.map(_.columns.map(_.name))

  /** The columns that have the PrimaryKey option, which only a single-column primary key gets */
  def primaryKeyOptions(t: m.Table): Seq[String] =
    t.columns.filter(_.options.contains(ColumnOption.PrimaryKey)).map(_.name)

  @Test
  def testCompositePrimaryKey(): Unit = {
    val model = createModel(
      "create table t (clientId integer not null, other integer not null, x integer, primary key (OTHER, clientid))"
    )
    assertEquals(Some(Seq("other", "clientId")), primaryKeyColumns(table(model, "t")))
  }

  @Test
  def testSingleColumnPrimaryKey(): Unit = {
    val model = createModel("create table t (clientId integer not null, other integer, primary key (clientid))")
    assertEquals(None, primaryKeyColumns(table(model, "t")))
    assertEquals(Seq("clientId"), primaryKeyOptions(table(model, "t")))
  }

  @Test
  def testSameCase(): Unit = {
    val model = createModel(
      """create table a ("clientId" integer not null, "Other" integer not null, primary key ("clientId", "Other"))""",
      """create table b ("clientId" integer not null, primary key ("clientId"))"""
    )
    assertEquals(Some(Seq("clientId", "Other")), primaryKeyColumns(table(model, "a")))
    assertEquals(Seq("clientId"), primaryKeyOptions(table(model, "b")))
  }

  @Test
  def testForeignKeyThatNamesTheReferencedColumns(): Unit = {
    val model = createModel(
      "create table parent (clientId integer not null, other integer not null, unique (clientId, other))",
      "create table child (c integer, o integer, foreign key (C, O) references parent (CLIENTID, Other))"
    )
    val Seq(fk) = table(model, "child").foreignKeys
    assertEquals(Seq("c", "o"), fk.referencingColumns.map(_.name))
    assertEquals(Seq("clientId", "other"), fk.referencedColumns.map(_.name))
  }

  @Test
  def testForeignKeyToThePrimaryKey(): Unit = {
    val model = createModel(
      "create table parent (clientId integer not null, primary key (clientid))",
      "create table child (c integer references parent)"
    )
    val Seq(fk) = table(model, "child").foreignKeys
    assertEquals(Seq("c"), fk.referencingColumns.map(_.name))
    assertEquals(Seq("clientId"), fk.referencedColumns.map(_.name))
  }

  @Test
  def testForeignKeyToTableOutsideTheModel(): Unit = {
    val a =
      sqlu"create table parent (clientId integer not null, primary key (clientid))" >>
      sqlu"create table child (c integer, foreign key (C) references parent (CLIENTID))" >>
      tdb.profile.createModel(Some(MTable.getTables(None, None, Some("child"), None)))
    val model = db.run(a.withPinnedSession).unsafeRunSync()
    assertEquals(Seq("child"), model.tables.map(_.name.table))
    assertEquals(Nil, model.tables.head.foreignKeys)
  }
}
