def arr : Array Char := #['r', 'o', 'y', 'g', 'b', 'v']

def dist (prev : Int) (next : Char) := if raw <= 0 then raw + 6 else raw 
  where raw := (arr.idxOf next) - prev

def foldFunc (next : Char) : (Int × Int) -> (Int × Int)
  | (count, prev) => (count + (dist prev next), arr.idxOf next)

def main : IO Unit := do
  let fileHandle <- IO.FS.Handle.mk "day2/input.txt" IO.FS.Mode.read
  let str <- IO.FS.Handle.readToEnd fileHandle
  IO.println $ (str.dropEnd 1).foldl (flip foldFunc) (0, 0)

#eval main
