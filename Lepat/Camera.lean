module

public import Lepat.Vector

/-!
Camera and ray implementation
-/

namespace Lepat

/-- Direction -/
public structure Ray where
  origin : Vec3 Float32
  direction : Vec3 Float32

namespace Ray

/-- Get ray position at some offset -/
public def get (r : Ray) (t : Float32) : Vec3 Float32 :=
  r.origin + r.direction * t

end Ray

/-- Structure generating rays -/
public structure Camera where
  private fromVecs ::
  origin  : Vec3 Float32
  base    : Vec3 Float32
  xcoef   : Vec3 Float32
  ycoef   : Vec3 Float32

namespace Camera

/-- Make camera from certain resolution -/
public def mk
  (width height : Nat)
  (origin direction approxUp : Vec3 Float32)
  : Camera :=

  -- Basis
  let forward := direction.normalize
  let right := (Vec3.cross forward approxUp).normalize
  let up := (Vec3.cross right forward).normalize

  -- Projection width and height
  let fw := Float32.ofNat width
  let fh := Float32.ofNat height
  let whmin := min fw fh

  -- Build camera
  {
    origin := origin,
    base := forward - (fw / (2 * whmin)) * right + (fh / (2 * whmin)) * up,
    xcoef := (1 / whmin) * right,
    ycoef := (-1 / whmin) * up
  }

/-- Generate ray for fragment coordinates -/
public def ray (self : Camera) (fx fy : Float32) : Ray :=
  {
    origin := self.origin,
    direction := (self.base + fx * self.xcoef + fy * self.ycoef).normalize
  }

end Camera

end Lepat
