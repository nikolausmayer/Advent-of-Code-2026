
def main(_args: List String) : IO Unit := do

  let barcodes ← IO.FS.lines (_args.getD 0 "err")

  let mut result := 0

  -- go over inputs, one line at a time
  for barcode in barcodes do
    --println! "\nCODE: {barcode}"

    -- first look for a length-1 solution, then length-2... etc until the
    -- full code length (which is always a solution)
    for candidate_length in [1:barcode.length+1] do
      --println! "test {candidate_length} {barcode.take candidate_length}"
      let mut knowns : Array Char := {}
      for c in [:candidate_length] do
        knowns := knowns.push (barcode.get! (.mk c))

      let mut failure := false
      for c in [:barcode.length] do
        let letter := (barcode.get! (.mk c))
        if letter == '?' then
          continue

        let check_idx := c % candidate_length
        --println! "check idx {c} -> {check_idx}"
        if knowns[check_idx]! == '?' then
          knowns := knowns.set! check_idx letter
          --println! "set idx {check_idx} := {knowns[check_idx]!}"
        else if knowns[check_idx]! != letter then
          --println! "mismatch idx {check_idx}: {knowns[check_idx]!} != {letter}"
          failure := true
          break
        --println! knowns

      if !failure then
        --println! "+ {candidate_length}"
        result := result + candidate_length
        break

  println! "total number of required instructions: {result}"

