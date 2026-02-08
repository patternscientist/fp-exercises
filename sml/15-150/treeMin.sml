
(* DDPJR @patternscientist *)

datatype tree = Leaf of int
              | Node of tree * tree

fun min (x : int, y : int) : int = if x < y then x else y

fun treeMin (Leaf n : tree) : int = n
  | treeMin (Node (tl,tr)) = min (treeMin(tl), treeMin(tr))
