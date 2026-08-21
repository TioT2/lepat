import Lepat
open Lepat

/-- Main functoin -/
def main : IO Unit := do
  -- Configure output image
  let width := 800
  let height := 600
  let camera := Lepat.Camera.mk
    width height
    #v[10, 10, 10]
    (Lepat.normalize #v[-1, -1, -1])
    #v[0, 1, 0]

  let scene : Lepat.Sphere := {
    center := #v[0, 0, 0],
    radius := 1,
    color := #v[0.30, 0.47, 0.80],
    emission := #v[0.0, 0.0, 0.0],
  }

  -- Configure output
  -- let out <- IO.getStdout
  let display <- IO.Process.spawn {
    cmd := "feh",
    args := #["-", "--auto-zoom", "--force-aliasing"],
    stdin := .piped,
    stdout := .inherit,
    stderr := .inherit,
  }
  let out := IO.FS.Stream.ofHandle display.stdin


  let renderer := (Lepat.Renderer.mk width height 4)
    |>.setCamera camera
    |>.setShape scene
    |>.nextFrame

  renderer.frame.writePnm out

  -- -- Render
  -- Lepat.pnmHeader out width height
  -- let sunDir := Lepat.normalize #v[0.30, 0.47, 0.80]
  -- for y in 0 ... height do
  --   for x in 0 ... width do
  --     let ray := camera.ray (Float32.ofNat x) (Float32.ofNat y)
  --     let intr := Lepat.Shape.intersect scene ray

  --     Lepat.pnmPixelV out $ if h : intr.isSome then
  --       let intr := intr.get h
  --       let light := Lepat.dotProduct sunDir intr.normal
  --       let color := intr.color.map fun x => (x * light * 255).toUInt8
  --       color
  --     else
  --       ray.direction.map fun x => ((x + 1) / 2 * 255).toUInt8
