(* I pledge that I did not use AI tools to generate this code. This work is entirely my own. *)

datatype expr =
  Int of int
| Var of string
| Add of expr * expr
| Sub of expr * expr
| Mul of expr * expr
| Let of string * expr * expr
| Lambda of string * expr
| Apply of expr * expr
| Tuple of expr list
| Record of (string * expr) list
| Proj of expr * string

datatype value =
  IntV of int
| StringV of string
| TupleV of value list
| Closure of string * expr * env
| RecordV of (string * value) list
withtype env = (string * value) list

fun eval env e =
  case e of
    Int i => IntV i
  | Var s => (case List.find (fn (x, _) => x = s) env of
                SOME (_, v) => v
              | NONE => raise Fail ("unbound var: " ^ s))
  | Add(e1, e2) =>
      (case (eval env e1, eval env e2) of
         (IntV i1, IntV i2) => IntV(i1 + i2)
       | _ => raise Fail "add expects integers")
  | Sub(e1, e2) =>
      (case (eval env e1, eval env e2) of
         (IntV i1, IntV i2) => IntV(i1 - i2)
       | _ => raise Fail "sub expects integers")
  | Mul(e1, e2) =>
      (case (eval env e1, eval env e2) of
         (IntV i1, IntV i2) => IntV(i1 * i2)
       | _ => raise Fail "mul expects integers")
  | Let(x, e1, e2) =>
      let val v = eval env e1
      in eval ((x, v) :: env) e2 end
  | Lambda(x, body) => Closure(x, body, env)
  | Apply(e1, e2) =>
      (case (eval env e1, eval env e2) of
         (Closure(x, body, clo_env), v2) => eval ((x, v2) :: clo_env) body
       | _ => raise Fail "apply non-function")
  | Tuple es => TupleV (map (eval env) es)
  | Record fields =>
      RecordV (map (fn (label, ex) => (label, eval env ex)) fields)
  | Proj(e, field) =>
      (case eval env e of
         RecordV pairs =>
           (case List.find (fn (l, _) => l = field) pairs of
              SOME (_, v) => v
            | NONE => raise Fail ("missing field: " ^ field))
       | _ => raise Fail "proj expects a record")

(* Test 1: Q1 program, should return IntV 15 under static scoping *)
val test1 = eval [] (
  Let("x", Int 10,
    Let("f", Lambda("y", Add(Var "x", Var "y")),
      Let("x", Int 100,
        Apply(Var "f", Int 5)))))

(* Test 2: Q4 program, should return IntV 6 *)
val test2 = eval [] (
  Let("r", Record[("a", Int 5), ("b", Lambda("x", Add(Var "x", Int 1)))],
    Apply(Proj(Var "r", "b"), Proj(Var "r", "a"))))

val _ = print("Test 1 (expect 15): ")
val _ = case test1 of IntV n => print(Int.toString n ^ "\n") | _ => print("failed\n")

val _ = print("Test 2 (expect 6): ")
val _ = case test2 of IntV n => print(Int.toString n ^ "\n") | _ => print("failed\n")