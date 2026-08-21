module

import Lepat.Vector
public import Lepat.Camera

/-!
Shape declaration and basic shapes
-/

namespace Lepat

/-- Descriptor of ray-shape intersection -/
public structure IntersectionInfo where
  /-- Distance from ray origin -/
  distance : Float32

  /-- Hit normal -/
  normal : Vector Float32 3

  /-- Surface color -/
  color : Vector Float32 3

  /-- Amount of light emitted by surface -/
  emission : Vector Float32 3

/-- Pathtraced shape class -/
public class Shape (shp : Type) where
  /-- Calculate complete intersectoin -/
  intersect (self : shp) (ray : Ray) : Option IntersectionInfo

  /-- Check if intersection between shape and ray exists -/
  checkIntersection (self : shp) (ray : Ray) : Bool :=
    (intersect self ray).isSome

/-- Shape of dynamic type -/
public structure DynShape where
  intersect (ray : Ray) : Option IntersectionInfo
  checkIntersection (ray : Ray) : Bool

public instance : Shape DynShape where
  intersect self := self.intersect
  checkIntersection self := self.checkIntersection

namespace DynShape

/-- Create dynamic shape from ordinary one -/
public def ofShape [Shape shp] (val : shp) : DynShape :=
  {
    intersect := Shape.intersect val,
    checkIntersection := Shape.checkIntersection val
  }

end DynShape

/-- Shape without data -/
public structure EmptyShape

public instance : Shape EmptyShape where
  intersect _ _ := none
  checkIntersection _ _ := False

/-- Sphere object descriptor -/
public structure Sphere where
  center : Vector Float32 3
  radius : Float32
  color : Vector Float32 3
  emission : Vector Float32 3

namespace Sphere

/-- Calculate squared intersection distance -/
public def intrDist (self : Sphere) (ray : Ray) : Option Float32 := do
  let oc := self.center - ray.origin
  let cproj := oc · ray.direction
  if cproj < 0.0 then failure
  let dist := quadrance oc - cproj * cproj
  if dist < -0.001 then failure
  let hip2 := self.radius * self.radius - dist
  if hip2 < 0.0 then failure
  return cproj - hip2.sqrt

end Sphere

public instance : Shape Sphere where
  intersect (self : Sphere) (ray : Ray) : Option IntersectionInfo := do
    let distance <- self.intrDist ray
    return {
      distance,
      normal := (1 / self.radius) * (ray.get distance - self.center),
      color := self.color,
      emission := self.emission,
    }

  checkIntersection (self : Sphere) (ray : Ray) : Bool :=
    (self.intrDist ray).isSome

end Lepat
