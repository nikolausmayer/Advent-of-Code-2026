
def main(_args: List String) : IO Unit := do
  let lines <- IO.FS.lines _args[0]!
  let H := lines.size
  let W := lines[0]!.length

  let mut squares := 0

  --find an upper left corner
  for y0 in [:H-1] do
    for x0 in [:W-1] do
      if (lines[y0]!.pos! (.mk x0)).get! == '#' then
        --find upper right corners
        --println! "{x0},{y0}"
        for x1 in [x0+1:W] do
          let dx := x1 - x0
          for dyp in [:2*dx] do
            let dy : Int := dyp - dx + 1
            let y1 := y0 + dy
            if y1 < 0 \/ y1 >= H then
              continue
            --println! "  check {x1},{y1} via {dyp},{dy},{dx}"
            if (lines[y1.toNat]!.pos! (.mk x1)).get! == '#' then
              let y2 := y0 + dx
              let x2 := x0 - dy
              if y2 < 0 \/ y2 >= H \/ x2 < 0 \/ x2 >= W then
                continue
              let y3 := y2 + dy
              let x3 := x2 + dx
              if y3 < 0 \/ y3 >= H \/ x3 < 0 \/ x3 >= W then
                continue
              if (lines[y2]!.pos! (.mk x2.toNat)).get! == '#' /\
                 (lines[y3.toNat]!.pos! (.mk x3.toNat)).get! == '#' then
                println! "{x0},{y0} -- {x1},{y1} -- {x2},{y2} -- {x3},{y3}"
                squares := squares + 1
              

  println! "there are {squares} squares"

