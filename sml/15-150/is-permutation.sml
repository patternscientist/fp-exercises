
(* DDPJR @patternscientist *)

(* member(x,l) ==> b
 *  REQUIRES: true
 *  ENSURES: b is true iff x is an element of l
 *)

fun member(x : int, [] : int list) : bool = false
  | member(x, x' :: l)                    = x = x' orelse member(x,l)

(* remove(x,l) ==> l'
 *  REQUIRES: member(x,l)
 *  ENSURES:  l' is the list obtained by removing the first instance of 
 *  x in l.
 *)
fun remove(x : int, [] : int list) = raise Fail "REQUIRES violated"
  | remove(x, x' :: l)             = if x = x' then l else x' :: remove(x,l)


fun isPermutation([] : int list, [] : int list) = true
  | isPermutation(l1, []) = false
  | isPermutation([], l2) = false
  | isPermutation(l1, x :: l2') = member(x,l1) andalso
  isPermutation(remove(x,l1),l2')

val l1 : int list =  [1,2,3]
val l2 : int list = [3,2,1]
val l3 : int list = [1,4,3,2]
val true  = isPermutation(l1,l2)
val false = isPermutation(l2,l3)
