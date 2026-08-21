module

public import Lepat.Random
public import Lepat.Vector
public import Lepat.Camera
public import Lepat.Shape

namespace Lepat

/-- Write PNM file header -/
public def pnmHeader (out : IO.FS.Stream) (width height : Nat) : IO Unit := do
  out.putStrLn "P6"
  out.putStrLn s!"{width} {height}"
  out.putStrLn "255"

/-- Write single pixel of PNM image -/
public def pnmPixel (out : IO.FS.Stream) (r g b : UInt8) : IO Unit := do
  out.write [r, g, b].toByteArray
  -- out.putStr s!"{r} {g} {b} "

/-- Write single vector pixel of pnm image -/
public def pnmPixelV (out : IO.FS.Stream) (v : Vec3 UInt8) : IO Unit := do
  out.write $ ByteArray.mk #[v.x, v.y, v.z]
  -- out.putStr s!"{v[0]} {v[1]} {v[2]} "

/-- Collector frame structure -/
public structure Frame where
  width : Nat
  height : Nat
  num : Nat
  data : Vector (Vec3 Float32) (width * height)

namespace Frame

/-- Create empty frame -/
public def empty (width : Nat) (height : Nat) : Frame :=
  {
    width,
    height,
    data := Vector.replicate _ (Vec3.mk 0 0 0),
    num := 0
  }

/-- Clear frame contents -/
public def clear (self : Frame) : Frame :=
  { self with data := Vector.replicate _ (Vec3.mk 0 0 0) }

/-- Frame index validation theorem -/
public theorem frame_index {w h x y : Nat} (hx : x < w) (hy : y < h) : y * w + x < w * h :=
  calc
    y * w + x < y * w + w := Nat.add_lt_add_left hx (y * w)
    _ = (y + 1) * w := by rw [Nat.add_mul, Nat.one_mul]
    _ ≤ h * w := Nat.mul_le_mul_right w (Nat.add_one_le_of_lt hy)
    _ = w * h := Nat.mul_comm h w

/-- Write currnet state of rendering as pnm image -/
public def writePnm (self : Frame) (out : IO.FS.Stream) : IO Unit := do
  pnmHeader out self.width self.height
  for hy : y in *... self.height do
    for hx : x in *... self.width do
      let color := self.data[y * self.width + x]'(frame_index hx hy)
      pnmPixelV out $ color.map fun x => ((x / self.num.toFloat32) * 255).toUInt8

end Frame

/-- Renderer -/
public structure Renderer (shp : Type) [Shape shp] where
  private fromFields ::
  /-- Target frame -/
  frame : Frame

  /-- Random number generator used during rendering -/
  random : Random.Xoshiro256ss

  /-- RayTraced shape -/
  shape : shp

  /-- Current camera -/
  camera : Camera

namespace Renderer

/-- Construct renderer -/
public def mk (width : Nat) (height : Nat) (seed : UInt64) : Renderer EmptyShape :=
  {
    frame  := Frame.empty width height,
    random := Random.Xoshiro256ss.mk seed,
    shape  := EmptyShape.mk,
    camera := Camera.mk width height (Vec3.mk 10 10 10) (Vec3.mk (-1) (-1) (-1)).normalize (Vec3.mk 0 1 0)
  }

/-- Change shape type -/
def mapShape [Shape α] (self : Renderer α) (f : α -> β) [Shape β] : Renderer β :=
  {
    frame := self.frame,
    random := self.random,
    camera := self.camera,
    shape := f self.shape
  }

/-- Set new camera -/
public def setCamera [Shape α] (self : Renderer α) (camera : Camera) : Renderer α :=
  { self with camera, frame := self.frame.clear }

/-- Set current shape -/
public def setShape [Shape α] (self : Renderer α) (shape : shp) [Shape shp] : Renderer shp :=
  self.mapShape (fun _ => shape)

/-- Frame access validation theorem -/
theorem frame_acc {w h x y : Nat} (hx : x < w) (hy : y < h) : y * w + x < w * h :=
  calc
    y * w + x < y * w + w := Nat.add_lt_add_left hx (y * w)
    _ = (y + 1) * w := by rw [Nat.add_mul, Nat.one_mul]
    _ ≤ h * w := Nat.mul_le_mul_right w (Nat.add_one_le_of_lt hy)
    _ = w * h := Nat.mul_comm h w

def randomUnitVec3 : Random.Random (Vec3 Float32) := do
  let pi := Float32.acos (-1)
  let k1 <- Random.randomUnitFloat32
  let k2 <- Random.randomUnitFloat32
  pure $ Vec3.fromSpherical (2 * pi * k1) (2 * k2 - 1).acos

/-- Render next frame -/
public def nextFrame [Shape α] (self : Renderer α) : Renderer α := Id.run $ do
  let maxBounce := 4
  let samples := 64

  let xtasksState
    : StateM Random.Xoshiro256ss (Vector (Task $ Vector (Vec3 Float32) self.frame.width) self.frame.height)
    := Vector.ofFnM fun y => do
      let random <- get
      let (r, random) := Random.randomUInt64.run random
      set random

      pure $ Task.spawn fun _ => Id.run $ do
        let mut random := Random.Splitmix64.mk r

        let line := Vector.ofFnM $ fun x => do
          let mut sum : Vec3 Float32 := (Vec3.mk 0 0 0)

          for _ in *...samples do
            let r <- get
            let (dx, r) := Random.randomUnitFloat32.run r
            let (dy, r) := Random.randomUnitFloat32.run r
            set r

            let mut ray := self.camera.ray (x.toNat.toFloat32 + dx) (y.toNat.toFloat32 + dy)
            -- collected color
            let mut color : Vec3 Float32 := (Vec3.mk 1 1 1)
            -- incoming light
            let mut light : Vec3 Float32 := (Vec3.mk 0 0 0)

            for _ in *...maxBounce do
              let intr := Lepat.Shape.intersect self.shape ray
              if h : intr.isSome then
                let intr := intr.get h
                light := light + color * intr.emission
                color := color * intr.color

                let r <- get
                let (dir, r) := randomUnitVec3.run r
                set r

                ray := {
                  origin := ray.get intr.distance + intr.normal * (0.01 : Float32),
                  direction := if dir.dot intr.normal >= 0 then dir else -dir
                }
              else
                break

            sum := sum + light
          pure sum

        StateT.run' line random

  let (xtasks, random) := xtasksState.run self.random

  -- Merge xtasks inside frame
  let merge : StateM (Vector (Vec3 Float32) (self.frame.width * self.frame.height)) Unit := do
    _ <- xtasks.mapFinIdxM $ fun y line hy => do
      _ <- line.get.mapFinIdxM $ fun x color hx => do
        let i := y * self.frame.width + x
        have hi := frame_acc hx hy
        modify $ fun tex => tex.set i (tex[i]'hi + color) hi
    pure ()

  let (_, texture) := merge.run self.frame.data

  { self with
    random,
    frame := { self.frame with data := texture, num := self.frame.num + samples }
  }

end Renderer

end Lepat
