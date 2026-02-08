datatype exp = Var of string
             | Int of int
             | Add of exp * exp
             | Mul of exp * exp
             | Not of exp
             | IfThenElse of exp * exp * exp


type environ = (string * int) list

(* lookup (env, x) ==> v
 * REQUIRES: (x, v) is in env, for some v
 * ENSURES: returns v
 *)
fun lookup ([] : environ, y : string) = raise Fail "REQUIRES violated"
  | lookup ((x,v)::xs, y) = if x = y then v else lookup (xs,y)

(* vars e ==> l
 * REQUIRES: true
 * ENSURES: l contains all vars in e
 *)
fun vars (Var x)              = [x]
  | vars (Int n)              = []
  | vars (Add (a,b))          = vars a @ vars b
  | vars (Mul (a,b))          = vars a @ vars b
  | vars (Not a)              = vars a
  | vars (IfThenElse (i,t,e)) = vars i @ vars t @ vars e


(* eval (env, e) ==> n
 * REQUIRES: (x, v) is in env for all x in (vars e)
 * ENSURES: n is the integer representing the 
 *          value of e given environment env
 *)
fun eval ([] : environ, _ : exp)  : int = raise Fail "REQUIRES violated"
 | eval (env, Var x)              = lookup (env,x)
 | eval (env, Int n)              = n
 | eval (env, Add (a,b))          = eval (env,a) + eval (env,b)
 | eval (env, Mul (a,b))          = eval (env,a) * eval (env,b)
 | eval (env, Not a)              = if eval (env,a) <> 0 then 0 else 1
 | eval (env, IfThenElse (i,t,e)) = if eval (env,i) <> 0 
                                    then eval (env,t) 
                                    else eval (env,e)


