module

/-!
Extended functoins for vectors
-/

namespace Lepat

/-- Vector dot product -/
public def dotProduct {n : Nat} {α : Type} [Add α] [Zero α] [Mul α] (lhs rhs : Vector α n) : α :=
  (Vector.zipWith (· * ·) lhs rhs).sum

/- Define dot product operator -/
infixl:72 " · " => dotProduct

/-- Calculate vector length -/
public def quadrance {n : Nat} {α : Type} [Add α] [Zero α] [Mul α] (v : Vector α n) : α :=
  dotProduct v v

/-- Calculate vector length -/
public def length {n : Nat} (v : Vector Float32 n) : Float32 :=
  (quadrance v).sqrt

/-- Normalize vector -/
public def normalize (v : Vector Float32 n) : Vector Float32 n :=
  v.map (· / length v)

/-- Calculate vector cross product -/
public def cross {α : Type} [Mul α] [Sub α] (a b : Vector α 3) : Vector α 3 :=
  #v[
    a[1] * b[2] - a[2] * b[1],
    a[2] * b[0] - a[0] * b[2],
    a[0] * b[1] - a[1] * b[0],
  ]

/-- Compute vector from spherical -/
public def fromSpherical (phi theta : Float32) : Vector Float32 3 :=
  #v[
    phi.cos * theta.sin,
    phi.sin * theta.sin,
    theta.cos
  ]

end Lepat
