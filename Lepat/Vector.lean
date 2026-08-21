module

/-!
Extended functoins for vectors
-/

namespace Lepat

/-- Specialized 3-component vector type -/
@[unbox]
public structure Vec3 (a : Type) where
  x : a
  y : a
  z : a

namespace Vec3

/-- Per-component mapping function -/
@[inline]
public def map (self : Vec3 a) (f : a -> b) : Vec3 b :=
  { x := f self.x, y := f self.y, z := f self.z }

/-- Splat component to vectors -/
@[inline]
public def splat (v : a) : Vec3 a := { x := v, y := v, z := v }

/-- Zip two vectors with some funciton -/
@[inline]
public def zip (self : Vec3 a) (othr : Vec3 b) (f : a -> b -> c) : Vec3 c :=
  { x := f self.x othr.x, y := f self.y othr.y, z := f self.z othr.z }

/-- Left folding without base -/
@[inline]
public def foldl' (self : Vec3 a) (f : a -> a -> a) : a :=
  f (f self.x self.y) self.z

end Vec3

public instance [HAdd a b c] : HAdd (Vec3 a) (Vec3 b) (Vec3 c) where
  hAdd l r := Vec3.zip l r (· + ·)
public instance [HSub a b c] : HSub (Vec3 a) (Vec3 b) (Vec3 c) where
  hSub l r := Vec3.zip l r (· - ·)
public instance [HMul a b c] : HMul (Vec3 a) (Vec3 b) (Vec3 c) where
  hMul l r := Vec3.zip l r (· * ·)
public instance [HDiv a b c] : HDiv (Vec3 a) (Vec3 b) (Vec3 c) where
  hDiv l r := Vec3.zip l r (· / ·)


public instance [HAdd a b c] : HAdd (Vec3 a) b (Vec3 c) where
  hAdd l r := Vec3.map l (· + r)
public instance [HSub a b c] : HSub (Vec3 a) b (Vec3 c) where
  hSub l r := Vec3.map l (· - r)
public instance [HMul a b c] : HMul (Vec3 a) b (Vec3 c) where
  hMul l r := Vec3.map l (· * r)
public instance [HDiv a b c] : HDiv (Vec3 a) b (Vec3 c) where
  hDiv l r := Vec3.map l (· / r)


public instance [HAdd a b c] : HAdd a (Vec3 b) (Vec3 c) where
  hAdd l r := Vec3.map r (l + ·)
public instance [HSub a b c] : HSub a (Vec3 b) (Vec3 c) where
  hSub l r := Vec3.map r (l - ·)
public instance [HMul a b c] : HMul a (Vec3 b) (Vec3 c) where
  hMul l r := Vec3.map r (l * ·)
public instance [HDiv a b c] : HDiv a (Vec3 b) (Vec3 c) where
  hDiv l r := Vec3.map r (l / ·)


public instance [Neg a] : Neg (Vec3 a) where
  neg v := v.map (- ·)

namespace Vec3

/-- Dot product -/
@[inline]
public def dot (self : Vec3 a) (othr : Vec3 b) [HMul a b c] [Add c] : c :=
  self.x * othr.x + self.y * othr.y + self.z * othr.z

/-- Dot product with self -/
@[inline]
public def quadrance (self : Vec3 a) [HMul a a b] [Add b] : b :=
  dot self self

/-- Vector length -/
@[inline]
public def length (self : Vec3 Float32) : Float32 :=
  self.quadrance.sqrt

/-- Calculate vector with same direction and unit length -/
@[inline]
public def normalize (self : Vec3 Float32) : Vec3 Float32 :=
  self / splat self.length

/-- Calculate vector cross product -/
@[inline]
public def cross (self : Vec3 a) (othr : Vec3 b) [HMul a b c] [Sub c] : Vec3 c :=
  {
    x := self.y * othr.z - self.z * othr.y,
    y := self.z * othr.x - self.x * othr.z,
    z := self.x * othr.y - self.y * othr.x,
  }

/-- Build 3-component vector from spherical -/
@[inline]
public def fromSpherical (phi theta : Float32) : Vec3 Float32 :=
  {
    x := phi.cos * theta.sin,
    y := phi.sin * theta.sin,
    z := theta.cos
  }

end Vec3

end Lepat
