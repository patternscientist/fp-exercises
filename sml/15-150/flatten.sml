(* DDPJR @patternscientist *)

(* flatten LL ==> L
 * REQUIRES: true
 * ENSURES: L is the concatenation of all lists in LL, in the same order.
 *)
fun flatten([] : int list list) : int list = []
  | flatten([] :: LL) = flatten(LL)
  | flatten((x::L) :: LL) = x :: flatten(L :: LL) 

val [] = flatten []
val [] = flatten [[]]
val [15, 15, 0] = flatten [[], [15,15], [], [], [], [0]] 
