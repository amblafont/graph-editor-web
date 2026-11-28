module Geometry.Curve exposing (Arc, Curve(..), ArcGeometry, arcGeometry, from, to, shiftFrom, shiftTo, point, middle)

import Geometry.Point as Point exposing (Point)
import Geometry.QuadraticBezier as Bez exposing (QuadraticBezier)

type alias Arc = {from : Point, to : Point, r : Float, center : Point }

type Curve = CurveBezier QuadraticBezier | CurveArc Arc

-- Geometry of the circle/arc actually drawn by
--   M from A |r| |r| 0 1 sweep to
-- `Arc.center` is only the editing control point: `from` and `to` do not lie
-- on the circle centred there, so it must not be used for tangents/angles.
type alias ArcGeometry =
    { center : Point
    , radius : Float
    , startAngle : Float
    , endAngle : Float
    , startTangent : Float
    , endTangent : Float
    , sweep : Float
    }

arcGeometry : Arc -> ArcGeometry
arcGeometry a =
    let
        (x1, y1) = a.from
        (x2, y2) = a.to
        (mx, my) = Point.middle a.from a.to
        hdx = (x1 - x2) / 2
        hdy = (y1 - y2) / 2
        halfChordSq = hdx * hdx + hdy * hdy
        sweep = if a.r < 0 then -1 else 1
        -- SVG inflates the radius when the chord is longer than the diameter.
        radius = max (abs a.r) (sqrt halfChordSq)
        factorSq =
            if halfChordSq <= 0 then 0
            else max 0 ((radius * radius - halfChordSq) / halfChordSq)
        -- W3C SVG F.6.5.2: with large-arc-flag = 1, the sign is negative
        -- exactly when the sweep flag is positive.
        signCenter = if sweep > 0 then -1 else 1
        factor = toFloat signCenter * sqrt factorSq
        center = (factor * hdy + mx, 0 - factor * hdx + my)
        startAngle = Point.pointToAngle (Point.subtract a.from center)
        rawEndAngle = Point.pointToAngle (Point.subtract a.to center)
        shortSpan = Point.distanceAngleSigned startAngle rawEndAngle
        -- Always take the large arc, in the direction given by the sweep flag.
        span = toFloat sweep * (2 * pi - abs shortSpan)
        turn = toFloat sweep * pi / 2
    in
    { center = center
    , radius = radius
    , startAngle = startAngle
    , endAngle = startAngle + span
    , startTangent = startAngle + turn
    , endTangent = startAngle + span + turn
    , sweep = toFloat sweep
    }

from : Curve -> Point
from c =
    case c of
        CurveBezier q -> q.from
        CurveArc a -> a.from

to : Curve -> Point
to c =
    case c of
        CurveBezier q -> q.to
        CurveArc a -> a.to

shiftFrom : Curve -> Float -> Point
shiftFrom c shift =
    case c of
        CurveBezier q -> Bez.shiftFrom q shift
        CurveArc a ->
            Point.towardsBentDiagonal a.from (Point.middle a.from a.to) (arcGeometry a).center shift

shiftTo : Curve -> Float -> Point
shiftTo c shift =
    case c of
        CurveBezier q -> Bez.shiftTo q shift
        CurveArc a ->
            Point.towardsBentDiagonal a.to (Point.middle a.from a.to) (arcGeometry a).center shift


point : Curve -> Float -> Point
point q t =
    case q of
        CurveBezier b -> Bez.point b t
        CurveArc a ->
            let g = arcGeometry a in
            Point.add g.center (Point.fromPolar g.radius (g.startAngle + t * (g.endAngle - g.startAngle)))

middle : Curve -> Point
middle q =
    case q of
        CurveBezier b -> Bez.middle b
        CurveArc a -> point q 0.5
