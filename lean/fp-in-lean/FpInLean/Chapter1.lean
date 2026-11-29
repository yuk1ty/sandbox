-- 1.3.1.1 Exercises

def joinStringWith (sep s1 s2 : String) : String := s1 ++ sep ++ s2

#eval joinStringWith ", " "one" "and another"

#check joinStringWith

def volume (h w d : Nat) : Nat := h * w * d

#eval volume 2 3 4

structure RectangularPrism where
  w : Float
  h : Float
  d : Float

def calculateVolume (rp : RectangularPrism) : Float := rp.w * rp.h * rp.d

#eval calculateVolume { w := 2.0, h := 3.0, d := 4.0 }

structure Point where
  -- Renaming constructor to 'point'. The default name is 'mk'.
  point ::
  x : Float
  y : Float

#check Point.point 1.5 2.8

structure Segment where
  p1 : Point
  p2 : Point

def length (s : Segment) : Float :=
  let dx := s.p2.x - s.p1.x
  let dy := s.p2.y - s.p1.y
  Float.sqrt (dx * dx + dy * dy)

#eval length { p1 := { x := 0.0, y := 0.0 }, p2 := { x := 3.0, y := 4.0 } }

-- inductive data type = ADT

def pred (n : Nat) : Nat :=
  match n with
  | Nat.zero => Nat.zero
  | Nat.succ k => k

#eval pred 5

def first {α : Type} (xs : List α) : Option α :=
  match xs with
  | [] => none
  | x :: _ => some x

#eval first [1, 2, 3]

#eval (first [] : Option Nat)

def List.findFirst? {α : Type} (xs: List α) (predicate : α -> Bool) : Option α :=
  match xs with
  | [] => none
  | x :: xs' =>
    if predicate x then
      some x
    else
      findFirst? xs' predicate

#eval List.findFirst? [1, 2, 3, 4] (fun x => x % 2 == 0)

def Prod.switch {α β : Type} (pair : α × β) : β × α :=
  (pair.2, pair.1)

#eval Prod.switch ("hello", 42)

def zip {α β : Type} (xs : List α) (ys : List β) : List (α × β) :=
  match xs, ys with
  | [], _ => []
  | _, [] => []
  | x :: xs', y :: ys' => (x, y) :: zip xs' ys'

#eval zip [1, 2, 3] ["a", "b", "c"]
