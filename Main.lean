import Lepat
open Lepat

/-- Main functoin -/
def main : IO Unit := do
  -- Configure output image
  let width := 320
  let height := 180
  let camera := Lepat.Camera.mk
    width height
    (Vec3.mk 5 5 5)
    (Vec3.mk (-1) (-1) (-1)).normalize
    (Vec3.mk 0 1 0)

  let scene := Lepat.Scene.empty
    |>.addShape ({
      center := (Vec3.mk 0 0 0),
      radius := 1,
      color := (Vec3.mk 0.30 0.47 0.80),
      emission := (Vec3.mk 0 0 0),
    } : Lepat.Sphere)
    |>.addShape ({
      center := (Vec3.mk 1 3 0),
      radius := 0.5,
      color := (Vec3.mk 0 0 0),
      emission := (Vec3.mk 1.0 1.0 1.0).map fun x => x * 100,
    } : Lepat.Sphere)
    |>.addShape ({
      normal := (Vec3.mk 0 1 0),
      offset := -2,
      color := (Vec3.mk 0.80 0.47 0.30),
      emission := (Vec3.mk 0 0 0)
    } : Lepat.Plane)

  let mut renderer := (Lepat.Renderer.mk width height 4)
    |>.setCamera camera
    |>.setShape scene
    |>.nextFrame

  let out <- IO.getStdout

  let startTime <- IO.monoNanosNow

  repeat do
    let begTime <- IO.monoNanosNow
    let begSamples := renderer.frame.num

    renderer := renderer.nextFrame
    renderer.frame.writePnm out

    let endTime <- IO.monoNanosNow
    let endSamples := renderer.frame.num
    let dt := (endTime - begTime).toFloat / 1_000_000_000
    let time := (endTime - startTime).toFloat / 1_000_000_000
    IO.eprintln s!"samples: {renderer.frame.num}, \
                sps: {(endSamples - begSamples).toFloat / dt} \
                avg. sps: {endSamples.toFloat / time},"
