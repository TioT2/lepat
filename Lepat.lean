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
public def pnmPixelV (out : IO.FS.Stream) (v : Vector UInt8 3) : IO Unit := do
  out.write $ ByteArray.mk v.toArray

/-- Collector frame structure -/
public structure Frame where
  width : Nat
  height : Nat
  num : Nat
  data : Vector (Vector Float32 3) (width * height)

namespace Frame

/-- Create empty frame -/
public def empty (width : Nat) (height : Nat) : Frame :=
  {
    width,
    height,
    data := Vector.replicate _ #v[0, 0, 0],
    num := 0
  }

/-- Clear frame contents -/
public def clear (self : Frame) : Frame :=
  { self with data := Vector.replicate _ #v[0, 0, 0] }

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
public structure Renderer where
  private fromFields ::
  /-- Target frame -/
  frame : Frame

  /-- Random number generator used during rendering -/
  random : Random.Xoshiro256ss

  /-- RayTraced shape -/
  shape : DynShape

  /-- Current camera -/
  camera : Camera

namespace Renderer

/-- Construct renderer -/
public def mk (width : Nat) (height : Nat) (seed : UInt64) : Renderer :=
  {
    frame  := Frame.empty width height,
    random := Random.Xoshiro256ss.mk seed,
    shape  := DynShape.ofShape EmptyShape.mk,
    camera := Camera.mk width height #v[10, 10, 10] (normalize #v[-1, -1, -1]) #v[0, 1, 0]
  }

/-- Set new camera -/
public def setCamera (self : Renderer) (camera : Camera) : Renderer :=
  { self with camera, frame := self.frame.clear }

/-- Set current shape -/
public def setShape (self : Renderer) (shape : shp) [Shape shp] : Renderer :=
  { self with shape := DynShape.ofShape shape, frame := self.frame.clear }

/-- Frame access validation theorem -/
theorem frame_acc {w h x y : Nat} (hx : x < w) (hy : y < h) : y * w + x < w * h :=
  calc
    y * w + x < y * w + w := Nat.add_lt_add_left hx (y * w)
    _ = (y + 1) * w := by rw [Nat.add_mul, Nat.one_mul]
    _ ≤ h * w := Nat.mul_le_mul_right w (Nat.add_one_le_of_lt hy)
    _ = w * h := Nat.mul_comm h w

/-- Render next frame -/
public def nextFrame (self : Renderer) : Renderer := Id.run $ do
  let mut random := self.random
  let mut texture := self.frame.data

  let sunDir := Lepat.normalize #v[0.30, 0.47, 0.80]
  for hy : y in *...self.frame.height do
    for hx : x in *...self.frame.width do
      let ray := self.camera.ray (Float32.ofNat x) (Float32.ofNat y)
      let intr := Lepat.Shape.intersect self.shape ray
      let color := if h : intr.isSome then
        let intr := intr.get h
        let light := Lepat.dotProduct sunDir intr.normal
        light * intr.color
      else
        ray.direction.map fun x => (x + 1) / 2

      texture := texture.set (y * self.frame.width + x) color (frame_acc hx hy)

  { self with
    random,
    frame := { self.frame with data := texture, num := self.frame.num + 1 }
  }

end Renderer

end Lepat
