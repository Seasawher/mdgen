module

import Std.WP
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
public def String.findWhereAll (line tgt : String) : Array Nat := Id.run do
  let mut result := #[]
  for i in [0:line.length - tgt.length + 1] do
    let rest := line.drop i
    if rest.startsWith tgt then
      result := result.push i
  return result

#guard String.findWhereAll "fuga fuga" "fuga" = #[0, 5]

open Std WP in
set_option experimental.vcgen true in
private theorem findWhereAll_toList (line tgt : String) :
    (line.findWhereAll tgt).toList =
      (List.range (line.length - tgt.length + 1)).filter (fun i => (line.drop i).startsWith tgt) := by
  generalize h : line.findWhereAll tgt = r
  apply Id.of_run_eq_wp h
  vcgen
  case inv1 =>
    exact fun pref _ result => result.toList = pref.filter (fun i => (line.drop i).startsWith tgt)
  all_goals grind [Legacy.Range.size, List.range_eq_range']

private theorem findWhereAll_size_le (line tgt : String) :
    (line.findWhereAll tgt).size ≤ line.length + 1 := by
  have h := List.length_filter_le (fun i => (line.drop i).startsWith tgt)
    (List.range (line.length - tgt.length + 1))
  rw [← findWhereAll_toList] at h
  grind [Array.length_toList, List.length_range]

private theorem findWhereAll_second_pos (line tgt : String)
    (h : 1 < (line.findWhereAll tgt).size) : 0 < (line.findWhereAll tgt)[1]! := by
  have hs : (line.findWhereAll tgt).toList.Pairwise (· < ·) := by
    rw [findWhereAll_toList]
    exact List.Pairwise.filter _ List.pairwise_lt_range
  have hlt := hs.rel_getElem_of_lt (i := 0) (j := 1) (by grind) (by simpa) (by decide)
  grind

/-- relace the part which is enclosed by `marker` with `tgt` -/
public def String.replaceEnclosed (line marker tgt : String) : String := Id.run do
  let occurence := findWhereAll line marker

  if hzero : occurence.size = 0 then
    return line

  else if hodd : occurence.size % 2 != 0 then
    return panic! s!"invalid number of {marker} appear."

  else
    have hsize : 1 < (line.findWhereAll marker).size := by grind
    let fst := occurence[0]!
    let snd := occurence[1]!
    have h : (line.drop (snd + marker.length)).copy.length < line.length := by
      have hl := findWhereAll_size_le line marker
      have hs := findWhereAll_second_pos line marker hsize
      grind [← String.length_toList, String.toList_copy_drop, List.length_drop]
    return (line.take fst).copy ++ tgt
      ++ replaceEnclosed (line.drop (snd + marker.length)).copy marker tgt
termination_by line.length

#guard "/-+-/ hello /-+-/ world!".replaceEnclosed "/-+-/" "sorry" = "sorry world!"
#guard
  let line := "/-+-/ fuga /-+-/ greet /-+-/ hoge /-+-/"
  line.replaceEnclosed "/-+-/" "sorry" = "sorry greet sorry"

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
