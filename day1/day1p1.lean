import Std.Data.HashMap
open Std (HashMap)

def parseString (s : String) : List Int := ((s.splitOn "\n").dropLast).map (String.toInt!)

def incrOrAdd (v : Option Int) : Option Int :=
  match v with
  | none => some 1
  | some n => some (n + 1)

def updateMap (m : HashMap Int Int) (v : Int) : HashMap Int Int := Std.HashMap.alter m v incrOrAdd

def createAmountMap (l : List Int) : HashMap Int Int := l.foldl updateMap Std.HashMap.emptyWithCapacity 

def getHighest (m : HashMap Int Int) : (Int × Int) := Std.HashMap.fold (λ (a, b) k v => if v > b then (k, v) else (a, b)) (0, 0) m

def removeHighest (m : HashMap Int Int) : HashMap Int Int := Std.HashMap.erase m (getHighest m).1

def getTopThree (m : HashMap Int Int) : Int := (getHighest m).1 * (getHighest (removeHighest m)).1 * (getHighest (removeHighest (removeHighest  m))).1

def main : IO Unit := do
  let fileHandle <- IO.FS.Handle.mk "day1/input.txt" IO.FS.Mode.read
  let str <- IO.FS.Handle.readToEnd fileHandle
  IO.println $ (getTopThree ∘ createAmountMap ∘ parseString) str

#eval main
