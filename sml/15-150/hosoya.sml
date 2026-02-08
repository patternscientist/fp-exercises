(* D.D.Poindexter, Jr  @patternscientist *)

(* hosoya: (int * int) -> int
 * REQUIRES: n,k >= 0
 * ENSURES:  hosoya(n,k) ==> H(n,k), the hosoya coefficient at the intersection of row n
 * and diagnonal k in the hosoya triangle.
 *) 
fun hosoya ((0,0) : int * int) : int = 1
  | hosoya ((1,0) : int * int) : int = 1
  | hosoya ((1,1) : int * int) : int = 1
  | hosoya ((2,1) : int * int) : int = 1
  | hosoya ((n,k) : int * int) : int = 
      if k < n-1 
      then hosoya (n-1,k) + hosoya (n-2,k) 
      else hosoya (n-1,k-1) + hosoya (n-2,k-2)

(* Testcases: *)

val 1 = hosoya (0,0)
val 2 = hosoya (2,0)
val 8 = hosoya (6,5)
