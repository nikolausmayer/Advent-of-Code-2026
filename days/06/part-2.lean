
import Std.Data.HashMap
import Std.Data.HashSet

def main (_args : List String) : IO Unit := do

  let input <- IO.FS.lines _args[0]!

  let mut all_lights : Std.HashSet Int := {}
  let mut map_light_to_neighbors : Std.HashMap Int (List Int) := {}

  for line in input do
    -- parse line
    let parts := (line.split '-').toArray
    let from_light := parts[0]!.toInt!
    let to_lights  := (parts[1]!.split ',').toArray 
                        |>.map String.Slice.copy
                        |>.map String.toInt!

    -- make a list of all light indices (because *of course* these aren't just 0..N)
    all_lights := all_lights.insert from_light
    for to_light in to_lights do
      all_lights := all_lights.insert to_light
  
    -- mark connections
    for to_light in to_lights do
      -- from -> to
      map_light_to_neighbors := map_light_to_neighbors.insertIfNew from_light {}
      map_light_to_neighbors := map_light_to_neighbors.modify from_light (fun l => l.append [to_light])
      -- to -> from
      map_light_to_neighbors := map_light_to_neighbors.insertIfNew to_light {}
      map_light_to_neighbors := map_light_to_neighbors.modify to_light (fun l => l.append [from_light])


  -- identify corners (i.e. nodes with 2 neighbors)
  let mut corners : List Int := {}
  for (f,ts) in map_light_to_neighbors do
    if ts.length == 2 then
      corners := corners.append [f]

  -- now I guess we just Dijkstra this thing? (again)
  let mut map_lightpair_to_distance : Std.HashMap (Prod Int Int) Int := {}
  for corner in corners do
    let mut expanded : Std.HashSet Int := {}
    let mut queue : Array (Int × Int) := {}
    queue := queue.push (corner, 0)
    while queue.size != 0 do
      let (current, distance) := queue[0]!
      queue := queue.drop 1
      if expanded.contains current then
        continue
      expanded := expanded.insert current
      map_lightpair_to_distance := map_lightpair_to_distance.insertIfNew (corner, current) distance
      map_lightpair_to_distance := map_lightpair_to_distance.insertIfNew (current, corner) distance
      for neighbor in map_light_to_neighbors[current]! do
        if !expanded.contains neighbor then
          queue := queue.push (neighbor, distance + 1)
  
  let side_length := all_lights.size.toFloat.sqrt.toInt32.toInt - 1

  -- now that we have all distances, we can infer coordinates
  -- first we need to choose axes; that'll be a->b and a->c for opposing corners b,c
  let origin := corners[0]!
  let mut xfar := 0
  let mut yfar := 0
  for i in [1:4] do
    let other_corner := corners[i]!
    if map_lightpair_to_distance[(origin, other_corner)]! > side_length then
      --(narrator's voice: "he was unreasonably proud of the little bit of math
      --                    he had derived to map one of the indices onto the 
      --                    fitting other two possibilities")
      xfar := corners[(i-1+1)%3 + 1]! --1,2,3 -> 0,1,2 -> 1,2,3 -> 1,2,0 -> 2,3,1
      yfar := corners[(i-1+2)%3 + 1]! --1,2,3 -> 0,1,2 -> 2,3,4 -> 2,0,1 -> 3,1,2
      --println! "found {origin} -> {xfar} {yfar} | {other_corner}"
      break

  -- now we can go over all lights and use the known distances-to-corners
  let mut map_light_to_xy : Std.HashMap Int (Prod Int Int) := {}
  for light in all_lights do
    --note to self: these are manhattan distances you absolute breadstick
    let dist_to_origin := map_lightpair_to_distance[(light, origin)]!
    let dist_to_xfar   := map_lightpair_to_distance[(light, xfar  )]!
    let dist_to_yfar   := map_lightpair_to_distance[(light, yfar  )]!
    --now, to_origin = (x + y), to_xfar = (width-x + y), to_yfar = (x + height-y)
    --example: O . . . X where to_origin = 4 (3   + 1)
    --         . . . @ .       to_xfar   = 2 (4-3 + 1)
    --         . . . . .       to_yfar   = 6 (3   + 4-1)
    --         . . . . .
    --         Y . . . .
    --and now it's time for a system-of-linear-equations
    -- to_origin = (x + y)  -->  x = to_origin - y
    -- to_xfar = (width - x + y)  -->  to_xfar = (width - (to_origin - y) + y)
    --                            -->  to_xfar = (width - to_origin + 2*y)
    --                            -->  y = (to_xfar - width + to_origin) / 2
    -- x = to_origin - y
    let y := (dist_to_xfar - side_length + dist_to_origin) / 2
    let x := dist_to_origin - y
    map_light_to_xy := map_light_to_xy.insertIfNew light (x, y)

  let actual_1 := map_light_to_xy.get! 1
  let actual_2 := map_light_to_xy.get! 2
  let actual_3 := map_light_to_xy.get! 3
  println! "light #1 is at {actual_1}"
  println! "light #2 is at {actual_2}"
  println! "light #3 is at {actual_3}"
  let da12 := actual_2.fst - actual_1.fst
  let db12 := actual_2.snd - actual_1.snd
  let da13 := actual_3.fst - actual_1.fst
  let db13 := actual_3.snd - actual_1.snd
  --println! "{da12} {db12} {da13} {db13}"

  let target_1 : (Prod Int Int) := (47, 30)
  let target_2 : (Prod Int Int) := (29, 59)
  let target_3 : (Prod Int Int) := (56, 35)
  let tda12 := target_2.fst - target_1.fst
  let tdb12 := target_2.snd - target_1.snd
  let tda13 := target_3.fst - target_1.fst
  let tdb13 := target_3.snd - target_1.snd
  --println! "{tda12} {tdb12} {tda13} {tdb13}"

  if da12 == tda12 then
    println! "x ok"
  else if da12 == -tda12 then
    println! "negate x"

  if db12 == tdb12 then
    println! "y ok"
  else if db12 == -tdb12 then
    println! "negate y"

  --ok at this point I don't actually want to *solve* for all possible
  --orientations of the grid. I'm just going to go ahead and say that those
  --checks I made *could* be extended to cover inverted axes etc, and continue
  --with my life
  --ergo: both axes need to be negated

  let shift_x := target_1.fst - (-actual_1.fst)
  let shift_y := target_1.snd - (-actual_1.snd)
  let actual_2026 := map_light_to_xy.get! 2026
  println! "light #2026 should be at ({-actual_2026.fst + shift_x},{-actual_2026.snd + shift_y})"
  

