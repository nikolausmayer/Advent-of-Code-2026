
import Init.Data.List.Basic
import Std.Data.HashMap

def main(_args: List String) : IO Unit := do

  let lines ← IO.FS.lines (_args.getD 0 "err")

  let mut roygbv : Std.HashMap Char Int := {}
  for c in "roygbv" do
    roygbv := roygbv.insert c roygbv.size
  
  --for (k,v) in roygbv do
  --  println! "{k} {v}"

  for input in lines do
    let mut waypoint := 0
    let mut rounds := 0
    for step in input do
      let next_waypoint := roygbv[step]!
      if next_waypoint <= waypoint then
        rounds := rounds + 1
      waypoint := next_waypoint
      --println! "  {step} ({waypoint}) -> {rounds * 6 + waypoint}"
    println! "total distance travelled: {rounds * 6 + waypoint}"

