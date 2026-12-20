**foobie** is a fork of [doobie](https://github.com/tpolecat/doobie) that aims to stay mostly source-compatible.

Currently contains the following changes:
- Scala 3 only (requires Scala 3.3+ and Java 17+)
- No `Read` or `Write` auto derivation (use `derives Read` / `derives Write` or `Read.derived` / `Write.derived`)
- Java time instances are available without an explicit import
- Removed `*IO` implicits in `doobie.implicits.*`
- PostGIS instances moved to the `foobie-postgis` module under `doobie.postgis.instances.{geography,geometry}`
- Added `zoobie` module for ZIO integration with an on-demand connection pool and ZIO Test query checking
- Added `iterator` / `iteratorWithChunkSize` on `Query` and `Query0`
- Removed `LogHandler` (override interpreters if you want to log)
- Removed `WeakAsync` (a `ConnectionIO` is almost always a database transaction and should not be mixed with an `IO` implementation)
- Removed `refined`, `specs2`, and `docs` modules

To use, add at least the core module to your project:
```scala
"io.github.guymers" %% "foobie-core" % <version>
```

Available modules:
- `foobie-free`
- `foobie-core`
- `foobie-mysql`
- `foobie-postgres`, `foobie-postgres-circe`, `foobie-postgis`
- `foobie-hikari`
- `foobie-munit`, `foobie-scalatest`, `foobie-weaver`
- `zoobie`
