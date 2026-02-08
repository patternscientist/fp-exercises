(* DDPJR @pattternscientist *)

datatype tree = Empty
              | Leaf of string
              | Node of tree * tree

datatype itree = iEmpty
               | iLeaf of string
               | iNode of itree * int * itree

(* I changed the order of some of the following declarations. In particular, I
* don't understand why they originally had iSize (and iSize') declared after
* instrument??? *) 

(* iSize : itree -> int
*  REQUIRES: true
*  ENSURES: iSize(t) is the number of leaves t has (i.e. the number of strings
*  it contains)
*)
fun iSize (iEmpty : itree) : int = 0
  | iSize (iLeaf _)              = 1
  | iSize (iNode (tl,i,tr))      = iSize tl + iSize tr

(* iSize' : itree -> int
*  REQUIRES: validate(t)
*  ENSURES: iSize'(t) = iSize(t) 
*)
fun iSize' (iEmpty : itree) : int = 0
  | iSize' (iLeaf s)              = 1
  | iSize' (iNode (tl,i,tr))      = i + 2 * iSize' tl

(* instrument : tree -> itree 
*  REQUIRES: true
*  ENSURES:  instrument(t) is the instrumented tree corresponding to t
*)
fun instrument (Empty: tree) : itree = iEmpty
  | instrument (Leaf s)              = iLeaf s
  | instrument (Node (tl,tr))        = let 
      val tl' : itree = instrument tl and tr' : itree = instrument tr 
      val imbalance : int = iSize' tr' - iSize' tl'
    in 
      iNode (tl',imbalance,tr') 
    end

(* validate : itree -> bool
*  REQUIRES: tree
*  ENSURES: validate(t) is whether or not t is valid instrumented tree (i.e.
*  whether the imbalance of every inner node of t is actually correct)
*)
fun validate (iEmpty : itree) : bool = true
  | validate (iLeaf _)               = true
  | validate (iNode (tl,i,tr))       = (i = iSize tr - iSize tl)

(* tiltLeft : itree -> itree 
*  REQUIRES: true
*  ENSURES: tiltLeft(t) is the tree obtained from t by selectively swapping the
*  left and right subtrees so that each inner node has a non-positive imbalance
*)
fun tiltLeft (iEmpty : itree) : itree = iEmpty
  | tiltLeft (iLeaf s)                = iLeaf s
  | tiltLeft (iNode (tl,i,tr))        = let
      val tl' : itree = tiltLeft tl and tr' : itree = tiltLeft tr
    in
      if i > 0 then iNode (tr',~i,tl') else iNode (tl',i,tr')
    end
