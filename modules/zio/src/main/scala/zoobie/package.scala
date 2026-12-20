package zoobie

import zio.ZIO

type DBIO[A] = ZIO[Any, DatabaseError, A]
