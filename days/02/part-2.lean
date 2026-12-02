
import Init.Data.List.Basic
import Std.Data.HashMap

def main(_args: List String) : IO Unit := do

  let lines ← IO.FS.lines (_args.getD 0 "err")

  let mut roygbv : Std.HashMap Char Int := {}
  for c in "roygbv" do
    roygbv := roygbv.insert c roygbv.size
  
  --for (k,v) in roygbv do
  --  println! "{k} {v}"

  for orig_input in lines do
    let mut countmap : Std.HashMap Char Nat := {}
    for c in orig_input do
      countmap := countmap.insertIfNew c 0
      countmap := countmap.modify c (fun n => n + 1)
    let best_steps_in_order : List Char := ['r', 'v', 'b', 'g', 'y', 'o']
    let mut input : String := ""
    for c in best_steps_in_order do
      let count := countmap.getD c 0
      for _ in [:count] do
        input := input ++ (String.singleton c)

    let mut waypoint := 0
    let mut rounds := 0
    for step in input do
      let next_waypoint := roygbv[step]!
      if next_waypoint <= waypoint then
        rounds := rounds + 1
      waypoint := next_waypoint
      --println! "  {step} ({waypoint}) -> {rounds * 6 + waypoint}"
    println! "maximum travel distance with reordering: {rounds * 6 + waypoint}"

