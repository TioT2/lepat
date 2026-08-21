import Lepat
open Lepat

/-- Main functoin -/
def main : IO Unit := do
  -- Configure output image
  let width := 320
  let height := 180
  let camera := Lepat.Camera.mk
    width height
    #v[5, 5, 5]
    (Lepat.normalize #v[-1, -1, -1])
    #v[0, 1, 0]

  let scene := Lepat.Scene.empty
    |>.addShape ({
      center := #v[0, 0, 0],
      radius := 1,
      color := #v[0.30, 0.47, 0.80],
      emission := #v[0.0, 0.0, 0.0],
    } : Lepat.Sphere)
    |>.addShape ({
      center := #v[1, 3, 0],
      radius := 0.5,
      color := #v[0, 0, 0],
      emission := #v[1.0, 1.0, 1.0].map fun x => x * 100,
    } : Lepat.Sphere)
    |>.addShape ({
      normal := #v[0, 1, 0],
      offset := -2,
      color := #v[0.80, 0.47, 0.30],
      emission := #v[0, 0, 0]
    } : Lepat.Plane)

  -- let scene : Lepat.Sphere := {
  --   center := #v[0, 0, 0],
  --   radius := 1,
  --   color := #v[0.30, 0.47, 0.80],
  --   emission := #v[1.0, 1.0, 1.0],
  -- }

  let mut renderer := (Lepat.Renderer.mk width height 4)
    |>.setCamera camera
    |>.setShape scene
    |>.nextFrame

  -- let display <- IO.Process.spawn {
  --   cmd := "feh",
  --   args := #["-", "--auto-zoom", "--force-aliasing"],
  --   stdin := .piped,
  --   stdout := .inherit,
  --   stderr := .inherit,
  -- }
  -- let display <- IO.Process.spawn {
  --   cmd := "ffplay",
  --   args := #["-f", "image2pipe", "-vf", "drawtext=text='%{frame_num}':x=10:y=10:fontsize=24:fontcolor=white:box=1:boxcolor=black@0.5", "-"],
  --   stdin := .piped,
  --   stdout := .inherit,
  --   stderr := .inherit,
  -- }
  -- let out := IO.FS.Stream.ofHandle display.stdin
  let out <- IO.getStdout

  repeat do
    IO.eprintln s!"samples: {renderer.frame.num}"
    renderer := renderer.nextFrame
    renderer.frame.writePnm out
