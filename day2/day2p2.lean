def arr : Array Char := #['r', 'o', 'y', 'g', 'b', 'v']
def counts : Array Int := Array.replicate 6 0

def inc (a : Array Int) (pos : Nat) := a.modify pos (.+1)

def countFold (a : Array Int) (c : Char) := inc a (arr.idxOf c) 

def main : IO Unit := do
  let fileHandle <- IO.FS.Handle.mk "day2/input.txt" IO.FS.Mode.read
  let str <- IO.FS.Handle.readToEnd fileHandle
  IO.println $ (str.dropEnd 1).foldl countFold counts

#eval main

/- I just used a calculator once I had the counts :( -/
