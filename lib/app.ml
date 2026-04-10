exception Already_Computed

open ParsingLib

type binop = Plus | Minus | Mult | Div | Val

type symbol = string
type term = 
| Var of int
| Sym of symbol * term list
| Num of int
| Is of term * expr
| Gt of expr * expr
| Lt of expr * expr

and expr = term * binop * term

type clause = term list

module SymbolRepr : (Map.OrderedType with type t = int * symbol) = struct
  type t = int * symbol
  let compare sym1 sym2 = 
    match sym1, sym2 with
    | (n1, _), (n2, _) when n1 > n2 -> 1
    | (n1, _), (n2, _) when n1 < n2 -> -1
    | (_, f1), (_, f2) ->
      if f1 > f2 then 1
      else if f1 < f2 then -1
      else 0
end

module Base = Map.Make(SymbolRepr)
type base = Ast.parsed_clause list Base.t

module VarMap = Map.Make(String)

type results = (string * term) list Seq.t

module Ref = Monad.BTRefMonad(struct type t = term end)
let (let*) = Ref.bind

let rec string_of_term (t : term) : string =
  match t with
  | Var x -> "var" ^ (string_of_int x)
  | Sym(f, []) -> f
  | Sym(f, [t]) -> f ^ "(" ^ (string_of_term t) ^ ")"
  | Sym(f, hd :: tl) -> f ^ "(" ^ (List.fold_left (fun str t -> str ^ ", " ^ (string_of_term t)) (string_of_term hd) tl)
  | Num x -> string_of_int x
  | Is _ -> failwith "Can't represent Is(...) term"
  | Lt _ -> failwith "Can't represent Lt term"
  | Gt _ -> failwith "Can't represent Gt term"

let rec view (t : term) : term Ref.t =
  match t with
  | Sym _ -> Ref.return t
  | Num _ -> Ref.return t
  | Is _  -> Ref.return t
  | Gt _ -> Ref.return t
  | Lt _ -> Ref.return t
  | Var r -> 
    (let* v = Ref.get r in
    match v with
    | Some (Var _ as v) ->
      let* next = view v in
      let* () = Ref.set r next in
      Ref.return next
    | Some(v) -> Ref.return v
    | None -> Ref.return t)

let rec contains_var (x : int) (t : term) : bool Ref.t=
  try let* t = view t in
  match t with
  | Var y      -> Ref.return (x = y)
  | Num _      -> Ref.return false
  | Is _       -> Ref.return false
  | Lt _       -> Ref.return false
  | Gt _       -> Ref.return false
  | Sym(_, ts) -> List.fold_left 
  (fun m t -> let* b = m in if b then raise Already_Computed else contains_var x t)
  (Ref.return false)
  ts
  with | Already_Computed -> Ref.return true

let rec unify (t1 : term) (t2 : term) : unit Ref.t=
  let* t1 = view t1 in
  let* t2 = view t2 in
  match t1, t2 with
  | Is _ , _ | _, Is _ -> Ref.fail
  | Var x, Var y when x = y -> Ref.return ()
  | Var x, t | t, Var x ->
    let* b = contains_var x t in
    if b then Ref.fail
    else Ref.set x t
  | Sym(f1, ts1), Sym(f2, ts2) ->
    if f1 = f2 && List.length ts1 = List.length ts2
    then List.fold_left2 (fun m t1 t2 -> let* () = m in unify t1 t2) (Ref.return ()) ts1 ts2
    else Ref.fail
  | Num x, Num y -> if x = y then Ref.return () else Ref.fail
  | _, _ -> Ref.fail

let fresh_copy (clause : Ast.parsed_clause) : (clause * int VarMap.t) Ref.t =
  let rec fresh_vars (t : Ast.parsed_term) (env : int VarMap.t) : (term * int VarMap.t) Ref.t =
    match t with
    | PTVar str ->
      if VarMap.mem str env then Ref.return (Var(VarMap.find str env), env)
      else let* r = Ref.new_ref None in
      Ref.return ( (Var r), VarMap.add str r env )

    | PTSym(f, ts) ->
      let* ts', env' = List.fold_right (fun t m -> let* tail, e = m in let* t', e' = fresh_vars t e in Ref.return (t' :: tail, e')) ts (Ref.return ([], env))
      in Ref.return (Sym(f, ts'), env')

    | PTIs(t, exp) -> 
      let* t', env' = fresh_vars t env in
      let* exp', env'' = parse_expr exp env' in
      Ref.return (Is(t', exp'), env'')

    | PTGt(exp1, exp2) ->
      let* exp1', env' = parse_expr exp1 env in
      let* exp2', env'' = parse_expr exp2 env' in
      Ref.return (Gt(exp1', exp2'), env'')

    | PTLt(exp1, exp2) ->
      let* exp1', env' = parse_expr exp1 env in
      let* exp2', env'' = parse_expr exp2 env' in
      Ref.return (Gt(exp1', exp2'), env'')

    | PTNum x -> Ref.return (Num x, env)

  and parse_expr (expr : Ast.parsed_expr) (env : int VarMap.t) : (expr * int VarMap.t) Ref.t =
      let v1, op, v2 = expr in
      let* t1, env' = fresh_vars v1 env in
      let* t2, env'' = fresh_vars v2 env' in
      match op with
      | Ast.Plus -> Ref.return ((t1, Plus, t2), env'')
      | Ast.Minus -> Ref.return ((t1, Minus, t2), env'')
      | Ast.Mult -> Ref.return ((t1, Mult, t2), env'')
      | Ast.Div -> Ref.return ((t1, Div, t2), env'')
      | Ast.Val -> Ref.return ((t1, Val, t2), env'')

  in List.fold_right (fun t m -> let* tail, e = m in let* t', e' = fresh_vars t e in Ref.return (t' :: tail, e')) clause (Ref.return ([], VarMap.empty))

let rec select (goal : term) (clauses : Ast.parsed_clause list) : term list Ref.t=
  match clauses with
  | clause :: clauses ->
    let* x = Ref.flip in
    if x then
      let* clause, _ = fresh_copy clause in
      if clause = [] then Ref.fail
      else let* () = unify (List.hd clause) goal in Ref.return (List.tl clause)
    else
      select goal clauses
  | [] -> Ref.fail

let eval_aexp exp =
  let v1, op, v2 = exp in
  let* t1 = view v1 in
  let* t2 = view v2 in
  match t1, op, t2 with
  | Num x, Plus, Num y -> Ref.return (Num (x + y))
  | Num x, Minus, Num y -> Ref.return (Num (x - y))
  | Num x, Mult, Num y -> Ref.return (Num (x * y))
  | Num x, Div, Num y -> Ref.return (Num (x / y))
  | Num x, Val, Num _ -> Ref.return (Num (x))
  | _ -> failwith "Can't evaluate this expression!"

let eval_ord exp1 exp2 op =
  let* v1 = eval_aexp exp1 in
  let* v2 = eval_aexp exp2 in
  match v1, v2 with
  | Num x, Num y -> if op x y then Ref.return () else Ref.fail
  | _ -> failwith "Can't evaluate this expression!"

let rec engine (goals : term list) (env : base) : unit Ref.t = 
  match goals with
  | [] -> Ref.return ()
  | Sym(f, ts) as goal :: goals ->
    begin
      let repr = (List.length ts, f) in
      match Base.find_opt repr env with
      | None -> Ref.fail
      | Some clauses -> 
        let* next_goals = select goal clauses in 
        engine (next_goals @ goals) env
    end
  | Var _ :: _ -> Ref.fail
  | Num _ :: _ -> Ref.fail
  | Is(t, exp) :: goals -> 
    let* value = eval_aexp exp in
    let* () = unify t value in engine goals env
  | Gt(exp1, exp2) :: goals -> let* () = eval_ord exp1 exp2 (>) in engine goals env
  | Lt(exp1, exp2) :: goals -> let* () = eval_ord exp1 exp2 (<) in engine goals env

let get_repr (pc : Ast.parsed_clause) : int * string = 
  match pc with
  | Ast.PTSym(f, ts) :: _ -> List.length ts, f
  | _ -> failwith "Invalid clause!"

let update_base (env : base) (clause : Ast.parsed_clause) : base =
  match clause with
  | Ast.PTSym _ :: _ ->
    let repr = get_repr clause in 
    if Base.mem repr env then
      let clauses = Base.find repr env in
      Base.add repr (clause :: clauses) env
    else
      Base.add repr [clause] env
  | _ -> failwith "Invalid clause!"

let eval (query : Ast.prog) (env : base) : results option * base option =
  match query with
  | Ast.Clauses clauses -> None, Some (List.fold_left update_base env clauses)
  | Ast.Query t ->
    let solutions = Ref.run (
      let* goal, namespace = fresh_copy t in 
      let* () = engine goal env in
      let namespace = VarMap.to_seq namespace |> List.of_seq in
      List.fold_left (fun m (var, int_ref) -> let* tail = m in let* t = view (Var int_ref) in Ref.return ((var, t) :: tail)) (Ref.return []) namespace
      ) in
      Some solutions, Some env
  | Ast.Quit -> None, None

let rec parse_answer (next_sol : results) : unit =
  match read_line () with
    | ";" -> write_solution next_sol
    | "." -> ()
    | _ -> print_endline "Invalid command! Answer either ';' or '.'"; parse_answer next_sol

and write_solution (sol : results) : unit =
  print_endline "";
  match Seq.uncons sol with
  | None -> print_endline "false.\n"
  | Some([], _) -> print_endline "true.\n"
  | Some(pairs, next) ->
    List.iter (fun (var, t) -> var ^ " = " ^ (string_of_term t) |> print_endline) pairs;
    print_endline "";
    parse_answer next

let parse (s : string) : Ast.prog =
  Parser.prog Lexer.read (Lexing.from_string s)

let run_prog (env : base) : base =
  let rec loop (env : base) : base = 
    try
      let query = read_line () |> parse in
      match eval query env with
      | None, Some env' -> loop env'
      | Some sol, Some _ -> write_solution sol; loop env
      | _ -> env
    with
    | Failure str -> print_endline str; loop env
    | _ -> print_endline "Invalid query!"; loop env
  in loop env
