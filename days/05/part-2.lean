
import Std.Data.HashSet

-- "base class interface"
structure Button where
  apply : (Int -> Int)
deriving Inhabited

--[*?]
def make_mul_button (mul_val : Int) : Button := 
  Button.mk (fun v => v * mul_val)

--[/?]
def make_div_button (div_val : Int) : Button := 
  Button.mk (fun v => v / div_val)

--[oct]
def make_oct_button : Button := 
  Button.mk (fun v => (String.ofList (Nat.toDigits 8 v.natAbs)).toInt!)

--[bksp]
def make_bksp_button : Button := 
  Button.mk (fun v => v / 10)

--[?->?]
def make_replace_button (replace_val : Char) (with_val : Char) : Button := 
  Button.mk (fun v => (v.repr.replace replace_val.toString with_val.toString).toInt!)

--[?]
def make_append_button (append_val : Int) : Button := 
  Button.mk (fun v => v * 10 + append_val)


def main (_args : List String) : IO Unit := do
  let input ← IO.FS.lines (_args.getD 0 "err")
  let button_inputs := (input[0]!).splitToList (· == ' ')

  let mut buttons : List Button := {}
  for button_input in button_inputs do
    let c2 : Char := (button_input.get! (.mk 1))
    if c2 == '*' then
      buttons := buttons ++ [make_mul_button (button_input.get! (.mk 2)).toString.toInt!]
    else if c2 == '/' then
      buttons := buttons ++ [make_div_button (button_input.get! (.mk 2)).toString.toInt!]
    else if c2 == 'o' then
      buttons := buttons ++ [make_oct_button]
    else if c2 == 'b' then
      buttons := buttons ++ [make_bksp_button]
    else if button_input.length > 3 then
      buttons := buttons ++ [make_replace_button (button_input.get! (.mk 1)) (button_input.get! (.mk 4))]
    else 
      buttons := buttons ++ [make_append_button (button_input.get! (.mk 1)).toString.toInt!]

  let mut seen_set : Std.HashSet Int := {}
  let mut stack    : Array Int := {}
  stack := stack.push 0
  while stack.size != 0 do
    let candidate := stack.back!
    stack := stack.pop
    --println! "{candidate} {stack.size}"
    if seen_set.contains candidate then
      continue
    seen_set := seen_set.insert candidate
    for i in [:buttons.length] do
      let next := buttons[i]!.apply candidate
      if next >= 10000 then
        continue
      if ! seen_set.contains next then
        --println! "push {candidate} #{i} {next}"
        stack := stack.push next

  let mut result := 0
  for n in seen_set do
    result := result + n
  println! "sum of every 4-digit number reachable: {result}"

