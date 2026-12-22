module

import Init.Data.String.Lemmas.TakeDrop

open String

/--
Syntax for String with break lines.
Note that trailing comma is not allowed
-/
syntax "[str|" str,+ "]" : term

macro_rules
  | `([str| $str]) => `($str ++ "\n")
  | `([str| $str, $strs:str,*]) => `($str ++ "\n" ++ [str| $strs,*])

#guard
  let expected :=
    "Hello, World!\
      \nhoge\n"
  let actual :=
    [str|
      "Hello, World!",
      "hoge"]
  expected = actual

/-- determines whether the string contains the given string and returns its first index -/
public def String.findWhere (line tgt : String) : Option Nat := Id.run do
  for i in [0:line.length - tgt.length + 1] do
    let rest := line.drop i
    if rest.startsWith tgt then
      return some i
  return none

#guard "hoge fuga".findWhere "fuga" = some 5
#guard "hoge fuga".findWhere "foo" = none
#guard "fuga fuga".findWhere "fuga" = some 0

/-- determines whether the string contains the given string and returns its all indexes -/
public def String.findWhereAll (line tgt : String) : Array Nat :=
  (Array.range (line.length - tgt.length + 1)).filter fun i => (line.drop i).startsWith tgt

private theorem findWhereAll_size_le (line tgt : String) :
    (line.findWhereAll tgt).size ≤ line.length + 1 := by
  calc
    (line.findWhereAll tgt).size ≤ (Array.range (line.length - tgt.length + 1)).size :=
      Array.size_filter_le
    _ = line.length - tgt.length + 1 := Array.size_range
    _ ≤ line.length + 1 := by omega

private theorem findWhereAll_second_pos (line tgt : String)
    (h : 1 < (line.findWhereAll tgt).size) : 0 < (line.findWhereAll tgt)[1] := by
  have hs : (line.findWhereAll tgt).toList.Pairwise (· < ·) := by
    unfold String.findWhereAll
    rw [Array.toList_filter, Array.toList_range]
    exact List.Pairwise.filter _ List.pairwise_lt_range
  have hlt := hs.rel_getElem_of_lt (i := 0) (j := 1) (by simp; omega) (by simpa) (by decide)
  simp at hlt
  omega

#guard String.findWhereAll "fuga fuga" "fuga" = #[0, 5]
#guard String.findWhereAll "あああ" "ああ" = #[0, 1]
#guard String.findWhereAll "あ" "" = #[0, 1]

private theorem one_lt_of_even_ne_zero (n : Nat) (hzero : n ≠ 0)
    (hodd : ¬ n % 2 != 0) : 1 < n := by
  simp at hodd
  omega

/-- relace the part which is enclosed by `marker` with `tgt` -/
public def String.replaceEnclosed (line marker tgt : String) : String :=
  let occurence := findWhereAll line marker
  if hzero : occurence.size = 0 then
    line
  else if hodd : occurence.size % 2 != 0 then
    panic! s!"invalid number of {marker} appear."
  else
    let hsize := one_lt_of_even_ne_zero occurence.size hzero hodd
    let fst := occurence[0]
    let snd := occurence[1]
    (line.take fst).copy ++ tgt
      ++ replaceEnclosed (line.drop (snd + marker.length)).copy marker tgt
termination_by line.length
decreasing_by
  have hl := findWhereAll_size_le line marker
  have hs := findWhereAll_second_pos line marker hsize
  change 1 < (line.findWhereAll marker).size at hsize
  simp [← String.length_toList, String.toList_copy_drop]
  simp [String.length_toList]
  omega

#guard "/-+-/ hello /-+-/ world!".replaceEnclosed "/-+-/" "sorry" = "sorry world!"
#guard
  let line := "/-+-/ fuga /-+-/ greet /-+-/ hoge /-+-/"
  line.replaceEnclosed "/-+-/" "sorry" = "sorry greet sorry"

#guard "前★中★後".replaceEnclosed "★" "置換" = "前置換後"
#guard "aaa".replaceEnclosed "aa" "x" = "x"
#guard "".replaceEnclosed "★" "x" = ""

/-- replace everything after `tgt` with `rep` -/
public def String.replaceAfter (line tgt rep : String) : String :=
  let index? := line.findWhere tgt
  match index? with
  | none => line
  | some index => (line.take index).copy ++ rep

#guard "def foo /- sorry -/ := hoge".replaceAfter "/- sorry -/" "sorry" = "def foo sorry"

/-- Replace the first occurrence of `tgt` in `line` with `rep`. -/
public def String.replaceFirst (line tgt rep : String) : String :=
  match line.findWhere tgt with
  | none => line
  | some idx => (line.take idx).copy ++ rep ++ (line.drop (idx + tgt.length)).copy

#guard "def Nat.zero := zero".replaceFirst "zero" "0" = "def Nat.0 := zero"
