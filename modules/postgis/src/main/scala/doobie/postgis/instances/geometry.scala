// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.postgis.instances

import doobie.util.invariant.*
import doobie.util.meta.Meta
import net.postgis.jdbc.*
import net.postgis.jdbc.geometry.*
import org.tpolecat.typename.*

import scala.reflect.ClassTag

object geometry {

  given PGgeometryType: Meta[PGgeometry] = Meta.Advanced.other[PGgeometry]("geometry")
  given PGbox3dType: Meta[PGbox3d] = Meta.Advanced.other[PGbox3d]("box3d")
  given PGbox2dType: Meta[PGbox2d] = Meta.Advanced.other[PGbox2d]("box2d")

  @SuppressWarnings(Array("org.wartremover.warts.AsInstanceOf", "org.wartremover.warts.Throw"))
  private def geometryType[A >: Null <: Geometry: TypeName](using A: ClassTag[A]): Meta[A] =
    PGgeometryType.timap[A](g =>
      try A.runtimeClass.cast(g.getGeometry).asInstanceOf[A]
      catch {
        case _: ClassCastException => throw InvalidObjectMapping(A.runtimeClass, g.getGeometry.getClass)
      },
    )(new PGgeometry(_))

  given GeometryType: Meta[Geometry] = geometryType[Geometry]
  given ComposedGeomType: Meta[ComposedGeom] = geometryType[ComposedGeom]
  given GeometryCollectionType: Meta[GeometryCollection] = geometryType[GeometryCollection]
  given LineStringType: Meta[LineString] = geometryType[LineString]
  given MultiLineStringType: Meta[MultiLineString] = geometryType[MultiLineString]
  given MultiPointType: Meta[MultiPoint] = geometryType[MultiPoint]
  given MultiPolygonType: Meta[MultiPolygon] = geometryType[MultiPolygon]
  given PointType: Meta[Point] = geometryType[Point]
  given PointComposedGeomType: Meta[PointComposedGeom] = geometryType[PointComposedGeom]
  given PolygonType: Meta[Polygon] = geometryType[Polygon]
}
