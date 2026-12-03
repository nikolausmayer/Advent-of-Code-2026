
def main(_args: List String) : IO Unit := do
  let lines <- IO.FS.lines _args[0]!
  let H := lines.size
  let W := lines[0]!.length

  let mut squares := 0

  --find an upper left corner
  for top in [:H-1] do
    for left in [:W-1] do
      if (lines[top]!.pos! (.mk left)).get! == '#' then
        --find upper right corners
        for right in [left+1:W] do
          if (lines[top]!.pos! (.mk right)).get! == '#' then
            let diff := right - left
            let bottom := top + diff
            if bottom >= H then
              continue
            --find lower left and right corners
            if (lines[bottom]!.pos! (.mk left)).get! == '#' /\
               (lines[bottom]!.pos! (.mk right)).get! == '#' then
              squares := squares + 1

  println! "there are {squares} squares"

