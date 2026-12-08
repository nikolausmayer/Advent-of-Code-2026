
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

  --for (f,ts) in map_light_to_neighbors do
  --  println! "{f} -> {ts}"

  let center_distance := all_lights.size.toFloat.sqrt.toInt32.toInt - 1

  -- the center is the only node that is the same distance from all 4 corners
  -- (because the grid is densely connected and square)

  -- identify corners (i.e. nodes with 2 neighbors)
  let mut corners : List Int := {}
  for (f,ts) in map_light_to_neighbors do
    if ts.length == 2 then
      corners := corners.append [f]

  -- now I guess we just Dijkstra this thing?
  -- find the only point that has the correct distance from all corners
  -- (2 corners would be enough but I am too lazy to find non-opposing corners..)
  let mut points_of_expected_distance := all_lights
  for corner in corners.take 4 do
    let mut expanded : Std.HashSet Int := {}
    let mut queue : Array (Int × Int) := {}
    queue := queue.push (corner, 0)
    while queue.size != 0 do
      let (current, distance) := queue[0]!
      queue := queue.drop 1
      if expanded.contains current then
        continue
      expanded := expanded.insert current
      --println! "{corner} -{distance}-> {current}"
      if distance != center_distance then
        points_of_expected_distance := points_of_expected_distance.erase current
      for neighbor in map_light_to_neighbors[current]! do
        if !expanded.contains neighbor then
          queue := queue.push (neighbor, distance + 1)
    
  if points_of_expected_distance.size != 1 then
    println! "oh no"
  println! "center light is #{points_of_expected_distance.toArray.back!}"

