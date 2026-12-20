// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.postgis.instances

import doobie.util.invariant.*
import doobie.util.meta.Meta
import net.postgis.jdbc.PGgeography
import net.postgis.jdbc.geometry.*
import org.tpolecat.typename.*

import scala.reflect.ClassTag

object geography {

  given PGgeographyType: Meta[PGgeography] = Meta.Advanced.other[PGgeography]("geography")

  @SuppressWarnings(Array("org.wartremover.warts.AsInstanceOf", "org.wartremover.warts.Throw"))
  private def geographyType[A >: Null <: Geometry: TypeName](using A: ClassTag[A]): Meta[A] =
    PGgeographyType.timap[A](g =>
      try A.runtimeClass.cast(g.getGeometry).asInstanceOf[A]
      catch {
        case _: ClassCastException => throw InvalidObjectMapping(A.runtimeClass, g.getGeometry.getClass)
      },
    )(new PGgeography(_))

  given MultiLineStringType: Meta[MultiLineString] = geographyType[MultiLineString]
  given MultiPolygonType: Meta[MultiPolygon] = geographyType[MultiPolygon]
  given PointComposedGeomType: Meta[PointComposedGeom] = geographyType[PointComposedGeom]
  given LineStringType: Meta[LineString] = geographyType[LineString]
  given MultiPointType: Meta[MultiPoint] = geographyType[MultiPoint]
  given PolygonType: Meta[Polygon] = geographyType[Polygon]
  given PointType: Meta[Point] = geographyType[Point]
}
