package doobie.postgres.instances

import doobie.util.meta.Meta
import org.postgresql.geometric.*

object geometric {

  // Geometric Types, minus PGline which is "not fully implemented"
  given PGboxType: Meta[PGbox] = Meta.Advanced.other[PGbox]("box")
  given PGcircleType: Meta[PGcircle] = Meta.Advanced.other[PGcircle]("circle")
  given PGlsegType: Meta[PGlseg] = Meta.Advanced.other[PGlseg]("lseg")
  given PGpathType: Meta[PGpath] = Meta.Advanced.other[PGpath]("path")
  given PGpointType: Meta[PGpoint] = Meta.Advanced.other[PGpoint]("point")
  given PGpolygonType: Meta[PGpolygon] = Meta.Advanced.other[PGpolygon]("polygon")
}
