(* DDPJR @patternscientist *)

fun mult([] : int list) : int = 1
  | mult(n :: l) = n * mult(l)

local
  fun multTailHelper([] : int list, acc : int) : int = acc
    | multTailHelper(n :: l, acc) = multTailHelper(l, n * acc)
in
  fun multTail(l : int list) : int = multTailHelper(l,1)
end

