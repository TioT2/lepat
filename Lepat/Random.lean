module

/-!
Pseudo-random number generator
-/

namespace Lepat.Random

-- Core definitions

/-- Random number generator state -/
public class RandomState (α : Type) where
  /-- Generate next basic random type -/
  next (self : α) : UInt64 × α

/-- Random generator -/
public structure Random (α : Type) where
  run [RandomState st] (state : st) : α × st

public instance : Monad Random where
  pure v := Random.mk fun st =>
    (v, st)
  bind ra f := Random.mk fun st =>
    let (a, st) := ra.run st
    (f a).run st

-- Some basic random generators

/-- Random generator for UInt64 -/
public def randomUInt64 : Random UInt64 :=
  Random.mk RandomState.next

/-- Float random generator -/
public def randomUnitFloat : Random Float := do
  pure ((<- randomUInt64).toFloat / (UInt64.size - 1).toFloat)

/-- Float32 random generator -/
public def randomUnitFloat32 : Random Float32 := do
  pure (<- randomUnitFloat).toFloat32

/-- Generate random vector -/
public def randomVector (rnd : Random α) : Random (Vector α n) :=
  Vector.ofFnM fun _ => rnd

-- Different random states implementation

/-- Splitmix64 generator random state -/
public structure Splitmix64 where
  state : UInt64

namespace Splitmix64

/-- Generate next random number -/
public def next (self : Splitmix64) : UInt64 × Splitmix64 :=
  let state' := self.state + 0x9E3779B97F4A7C15
  let r := state'
  let r := (r ^^^ (r >>> 30)) * 0xBF58476D1CE4E5B9
  let r := (r ^^^ (r >>> 27)) * 0x94D049BB133111EB
  (r ^^^ (r >>> 31), Splitmix64.mk state')

/-- Split random generator generator -/
public def split (self : Splitmix64) : Splitmix64 × Splitmix64 :=
  let (n, self) := self.next
  (Splitmix64.mk n, self)

end Splitmix64

public instance : RandomState Splitmix64 where
  next := Splitmix64.next

/-- xoshiro256** random generator -/
public structure Xoshiro256ss where
  ofState ::
  s0 : UInt64
  s1 : UInt64
  s2 : UInt64
  s3 : UInt64

namespace Xoshiro256ss

/-- Construct xoshiro256ss PRNG -/
public def mk (seed : UInt64) : Xoshiro256ss :=
  let rnd : Random Xoshiro256ss := do
    pure (ofState (<- randomUInt64) (<- randomUInt64) (<- randomUInt64) (<- randomUInt64))
  (rnd.run (Splitmix64.mk seed)).fst

/-- Generate next uint64 -/
public def next (self : Xoshiro256ss) : UInt64 × Xoshiro256ss :=
  let rotl (n : UInt64) (c : Nat) : UInt64 := UInt64.ofBitVec (n.toBitVec.rotateLeft c)
  let { s0, s1, s2, s3 } := self
  let result := (rotl (s1 * 5) 7) * 9
  let t := s1 <<< 17

  let s2 := s2 ^^^ s0
  let s3 := s3 ^^^ s1
  let s1 := s1 ^^^ s2
  let s0 := s0 ^^^ s3

  let s2 := s2 ^^^ t
  let s3 := rotl s3 45
  (result, { s0, s1, s2, s3 })

end Xoshiro256ss

public instance : RandomState Xoshiro256ss where
  next := Xoshiro256ss.next

end Lepat.Random
