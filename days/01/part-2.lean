
import Init.Data.List.Basic
import Std.Data.HashMap

def main(_args: List String): IO Unit := do
  let lines ← IO.FS.lines (_args.getD 0 "err")

  let numbers := lines.map (fun e => e.toInt!)

  let mut countmap : Std.HashMap Int Int := {}

  for n in numbers do
    countmap := countmap.insertIfNew n 0
    countmap := countmap.modify n (fun v => v + 1)

  let mut pairslist := countmap.toArray
  pairslist := pairslist.qsort (fun a b => a.snd < b.snd)
  pairslist := pairslist.take 3  -- or pairslist[:3]
  let mut product := 1
  for a in pairslist do
    --println! "{a.fst} -> {a.snd}"
    product := product * a.fst

  println! "product of 3 least frequent numbers is {product}"

  --return 0

