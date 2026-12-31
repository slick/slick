# Building and testing Slick

Run sbt from the repository root. The sbt 2 launcher joins all its arguments into one command line, so give
several commands as one quoted argument separated by `;`.

```bash
sbt testAll               # what CI runs: all test suites, then the scaladoc builds
sbt testkit/test          # incremental: skips suites that passed before and are unaffected by your changes
sbt testkit/testFull      # every testkit suite
sbt testkit/DocTest/test  # the examples in the manual
sbt "++3.x testkit/test"  # under the Scala 3 version in `crossScalaVersions` (likewise ++2.12.x, ++2.13.x)
```

## Selecting testkit tests

Most of Slick's tests are testkit test classes in `com.typesafe.slick.testkit.tests` (`slick-testkit/src/main`).
sbt does not run them as suites of their own. Each *profile test* in `slick.test.profile` (`slick-testkit/src/test`),
such as `H2MemTest` or `PostgresTest`, runs all of them against one database, so a test's name is the test class, the
method and the database's config name: `com.typesafe.slick.testkit.tests.JoinTest.testJoin[h2mem]`. A `testOnly`
pattern selects profile tests, never testkit test classes (`testkit/testOnly *JoinTest*` runs nothing); to select
tests within the profile tests, pass arguments to junit-interface after `--`:

```bash
# One test
sbt "testkit/testOnly slick.test.profile.H2MemTest -- com.typesafe.slick.testkit.tests.JoinTest.testJoin[h2mem]"
# One test class
sbt "testkit/testOnly slick.test.profile.H2MemTest -- *.JoinTest.*"
# One test class on every database (service databases only if enabled, see below)
sbt "testkit/testOnly slick.test.profile.* -- *.JoinTest.*"
# Several patterns: a test runs if it matches any of them
sbt "testkit/testOnly slick.test.profile.H2MemTest -- *.JoinTest.testJoin[*] *.TransactionTest.*"
```

Each argument that does not start with `-` or `+` is a glob matched against the whole test name, with `*`
matching any characters. Alternatively, `--tests=<regex>` matches a regular expression against the method name and
database name only (`testJoin[h2mem]`), so `--tests=testJoin.*` runs the `testJoin` method of every test class that
has one; it reports every test it skips as ignored. junit-interface silently ignores options it does not know, such as
`-z`: in `-z <name>`, `<name>` is an ordinary glob.

The other suites in `slick-testkit/src/test` are ordinary test classes, which `testOnly` selects by class name,
e.g. `sbt "testkit/testOnly slick.test.codegen.*"`. Before running the codegen tests, delete the generated
sources so they are regenerated: `rm -rf target/out/jvm/scala-*/slick-testkit/src_managed`.

## Setting system properties for tests

Tests run in forked JVMs, which do not receive `-D` options given to sbt itself. junit-interface sets
`-Dkey=value` arguments given after `--` in the test JVM. To print the SQL statements that tests execute:

```bash
sbt "testkit/testOnly slick.test.profile.H2MemTest -- +q -Dlog.jdbc.statement=debug *.JoinTest.*"
```

`+q` shows the output of passing tests, which the build's default `-q` hides. The other logger properties are
listed in [common-test-resources/logback.xml](common-test-resources/logback.xml).

## Testing against PostgreSQL, MySQL, Oracle, DB2 and SQL Server

The embedded databases (H2, Derby, HSQLDB, SQLite) are always tested. The others are *service databases*: their
profile tests report every test as ignored, and pass, unless the database is enabled in the testkit configuration.
[test-dbs/testkit-databases.conf](test-dbs/testkit-databases.conf) holds connection settings matching the
containers below, with every database disabled. Each database is enabled by its `<name>.enabled = true` setting, where
`<name>` is `postgres`, `mysql`, `oracle`, `db2` or `sqlserver-sqljdbc`.

[mise.toml](mise.toml) runs the databases as [mise daemons](https://mise.jdx.dev/daemons.html) (mise 2026.10.24 or
later), one set of containers per checkout. The main checkout publishes each database on the port
[docker-compose.yml](docker-compose.yml) uses; a linked git worktree publishes it on a port derived from the worktree's
path, so several worktrees can test at once. mise exports the ports as `POSTGRES_PORT`, `MYSQL_PORT`, `ORACLE_PORT`,
`SQLSERVER_PORT` and `DB2_PORT` to commands run through it, and `testkit-databases.conf` uses them in place of the
default ports. mise does not pull images: `docker pull` each image before its first start.

```bash
mise daemons start postgres   # waits until the database accepts connections
mise daemons stop             # stops and removes this checkout's containers, with their data
```

A separate clone is a main checkout too, so it uses the same default ports, and mise refuses to start a database whose
port another clone's database holds. Don't run the tests then: they would connect to the other clone's database. Either
stop that one, or give this clone another port in an uncommitted `mise.local.toml`: copy the whole `[daemons.<name>]`
table from `mise.toml`, change `base`, and set `container_port` to the original `base` if the table has none.

Without mise, `docker compose up -d postgres` starts the same database on the default port, shared by every checkout.

The test JVM reads the configuration file named by the system property `slick.testkit-config`, or else by the
environment variable `SLICK_TESTKIT_CONFIG` (default: `test-dbs/testkit.conf`), with system properties overriding
its settings. For a `testOnly` run, pass both as arguments after `--`:

```bash
mise x -- sbt --server "testkit/testOnly slick.test.profile.PostgresTest -- -Dslick.testkit-config=test-dbs/testkit-databases.conf -Dpostgres.enabled=true"
```

`testFull` and `testAll` take no arguments, so put the settings in a file and name it in `SLICK_TESTKIT_CONFIG`.
Files matching `test-dbs/*.local.conf` are ignored by git:

```hocon
# test-dbs/postgres.local.conf
include "testkit-databases.conf"
postgres.enabled = true
```

```bash
SLICK_TESTKIT_CONFIG=test-dbs/postgres.local.conf mise x -- sbt --server testkit/testFull
```

Use `testFull`: `test` would skip the profile tests that passed before, including those that passed with every test
ignored, because the testkit configuration is not among its inputs. Test JVMs inherit the environment of the sbt
server, and by default the `sbt` command hands its commands to a background server, which keeps the environment it
was started with. `--server` runs sbt in the foreground with the current environment, which is also how the ports
mise exports reach the tests. CI runs `testAll` with
[test-dbs/testkit.github-actions.conf](test-dbs/testkit.github-actions.conf), which enables every service database.

Testing a service database drops and recreates its test database (`slick_test` on PostgreSQL) and the tables in it,
so two runs against the same server interfere with each other: run tests in two checkouts at once only with each
checkout's own mise containers. To test databases installed without Docker, see
[test-dbs/README.md](test-dbs/README.md).

## Coverage runs fail with `FileNotFoundException: .../scoverage-data/scoverage.measurements...`

sbt 2's disk cache (`~/.cache/sbt/v2`) can restore a module's compiled classes without the `scoverage-data` directory
that a coverage-instrumented compile creates next to them, and the instrumented code then cannot record measurements.
Delete `~/.cache/sbt/v2` and rerun. CI turns the disk cache off for coverage builds for the same reason.
