module

import Lepat.Vector

/-!
Camera and ray implementation
-/

namespace Lepat

/-- Direction -/
public structure Ray where
  origin : Vector Float32 3
  direction : Vector Float32 3

namespace Ray

/-- Get ray position at some offset -/
public def get (r : Ray) (t : Float32) : Vector Float32 3 :=
  r.origin + t * r.direction

end Ray

/-- Structure generating rays -/
public structure Camera where
  private fromVecs ::
  origin  : Vector Float32 3
  base    : Vector Float32 3
  xcoef   : Vector Float32 3
  ycoef   : Vector Float32 3

namespace Camera

/-- Make camera from certain resolution -/
public def mk
  (width height : Nat)
  (origin direction approxUp : Vector Float32 3)
  : Camera :=

  -- Basis
  let forward := normalize direction
  let right := normalize $ cross forward approxUp
  let up := normalize $ cross right forward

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
    direction := normalize $ self.base + fx * self.xcoef + fy * self.ycoef
  }

end Camera

end Lepat
