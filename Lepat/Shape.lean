module

public import Lepat.Vector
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

/-- Scene shape -/
public structure Scene where
  shapes : Array DynShape

namespace Scene

/-- Make empty scene -/
public def empty : Scene := { shapes := #[] }

/-- Add shape to scene -/
public def addShape {α : Type} (self : Scene) (shape : α) [Shape α] : Scene :=
  let dyn := DynShape.ofShape shape
  { self with shapes := self.shapes.push dyn }

end Scene

public instance : Shape Scene where
  intersect scn ray := Id.run $ do
    let mut nearest := Float.Model.UnpackedFloat.infinity .positive
      |> Float32.Model.pack
      |> Float32.ofModel
    let mut bestIntr := none
    for shp in scn.shapes do
      let intr := shp.intersect ray
      if h : intr.isSome then
        let intr := intr.get h
        if intr.distance < nearest then
          bestIntr := some intr
          nearest := intr.distance
    pure bestIntr

  checkIntersection scn ray := Id.run $ do
    for shape in scn.shapes do
      if shape.checkIntersection ray then
        return True
    return False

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

/-- Flat plane -/
public structure Plane where
  normal : Vector Float32 3
  offset : Float32
  color : Vector Float32 3
  emission : Vector Float32 3

namespace Plane

/-- Calculate plane from base -/
public def fromBase
  (normal base : Vector Float32 3)
  (color emission : Vector Float32 3)
  : Plane :=
  let normal := normalize normal
  let offset := normal · base
  { normal, offset, color, emission }

/-- Calculate intersection distance (may be negative) -/
public def intrDist (self : Plane) (ray : Ray) : Float32 :=
  (self.offset - (dotProduct ray.origin self.normal)) / (dotProduct ray.direction self.normal)

end Plane

public instance : Shape Plane where
  intersect (self : Plane) (ray : Ray) : Option IntersectionInfo := do
    let dist := self.intrDist ray
    if dist < 0 then failure
    pure {
      distance := dist,
      normal := self.normal,
      color := self.color,
      emission := self.emission,
    }

  checkIntersection (self : Plane) (ray : Ray) : Bool :=
    self.intrDist ray > 0

end Lepat
