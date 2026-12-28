
type bop = Mult | Div | Add | Sub | Eq | Lt | Gt | Leq | Geq | Neq | And | Or

type ident = string
                                                                         
type expr =
  | Int of int
  | Bool of bool
  | Var of ident
  | Binop of bop * expr * expr
  | If of expr * expr * expr
  | Let of ident * expr * expr

module M = Map.Make(String)

type env = string M.t
  
let alphaeq (e1 : expr) (e2 : expr) : bool =
  let rec alphaeq' e1 e2 (dic : env) =
    match e1,e2 with
    | Int a , Int b -> a = b
    | Bool b1 , Bool b2 -> b1 = b2
    | Var x , Var y -> if M.find_opt x dic = None then x = y else M.find x dic = y
    | Binop(_,x1,x2) , Binop(_,y1,y2) -> (alphaeq' x1 y1 dic) && (alphaeq' x2 y2 dic)
    | If(x1,x2,x3) , If(y1,y2,y3) -> (alphaeq' x1 y1 dic) && (alphaeq' x2 y2 dic) && (alphaeq' x3 y3 dic)
    | Let(x,x1,x2) , Let(y,y1,y2) -> (alphaeq' x1 y1 dic) && (alphaeq' x2 y2 (M.add x y dic))
    | _ -> false 
  in alphaeq' e1 e2 M.empty

(* WOLNE VAR W E*)
let free_var (e : expr) : ident list=
  let rec free_var' (e : expr) (bound : ident list) =
    match e with
    | Int n -> []
    | Bool b -> []
    | Var ident -> if List.mem ident bound then [] else [ident]
    | Binop(_,e1,e2) -> (free_var' e1 bound) @ (free_var' e2 bound)
    | If(e1,e2,e3) -> (free_var' e1 bound) @ (free_var' e2 bound) @ (free_var' e3 bound)
    | Let(id,e1,e2) -> (free_var' e1 bound) @ (free_var' e2 (id::bound))
  in List.sort_uniq compare (free_var' e [])

(* CZY LISTA SET1 ZAWIERA SIE W SET2 *)
let rec belongs (set1 : ident list) (set2 : ident list) : bool =
  match set1 with
  | hd::tl -> if List.mem hd set2 then belongs tl set2 else false
  | [] -> true

(* CZY E1 E2 SA ROWNOWAZNE *) 
let equiv e1 e2 e_free_vars =
  alphaeq e1 e2 && belongs (free_var e1) e_free_vars && belongs (free_var e2) e_free_vars

(* WSZYSTKIE PODWYRAZENIA E *)
let rec sub_expr (e : expr) : expr list =
  match e with
  | Binop (_, e1, e2) ->
    e :: (sub_expr e1 @ sub_expr e2)
  | If (e1, e2, e3) ->
    e :: (sub_expr e1 @ sub_expr e2 @ sub_expr e3)
  | Let (_, e1, e2) ->
    e :: (sub_expr e1 @ sub_expr e2)
  | _ -> []

(* CZY EX MA ROWNOWAZNE WYRAZENIA W E OPROCZ SIEBIE*)
let has_equiv (ex : expr) (e : expr) : bool =
  let rec has_equiv' ex e_free_var e_sub_expr i =
    match e_sub_expr with
    | [] -> i > 1
    | x :: tl -> if equiv ex x e_free_var
      then has_equiv' ex e_free_var tl (i+1)
      else has_equiv' ex e_free_var tl i
    in has_equiv' ex (free_var e) (sub_expr e) 0

(* CZY EX MA ROWNOWAZNE WYRAZENIE W E_LIST *)
let rec is_in (ex : expr) (e_list : expr list) (e_free_var : ident list) =
  match e_list with
  | [] -> false
  | x :: tl -> if equiv ex x e_free_var 
    then true
    else is_in ex tl e_free_var

(* PODWYRAZENIA E DO ZASTAPIENIA *)
let equiv_sub (e : expr) : expr list =
  let all_sub = sub_expr e in
  let e_free_var = free_var e in
  let rec find_duplicates acc all_sub =
    match all_sub with
    | [] -> acc
    | x :: tl -> if has_equiv x e && not (is_in x acc e_free_var) 
      then find_duplicates (x :: acc) tl
      else find_duplicates acc tl
    in find_duplicates [] all_sub

let subst (new_var : expr) (to_replace : expr) (e : expr) = 
  let rec subst' new_var to_replace e og_e =
    if equiv e to_replace (free_var og_e) then new_var else
      match e with
      | Binop(op,e1,e2) -> Binop(op,subst' new_var to_replace e1 og_e,subst' new_var to_replace e2 og_e)
      | If(e1,e2,e3) -> If(subst' new_var to_replace e1 og_e,subst' new_var to_replace e2 og_e,subst' new_var to_replace e3 og_e)
      | Let(x,e1,e2) -> Let(x,subst' new_var to_replace e1 og_e,subst' new_var to_replace e2 og_e)
      | _ -> e
    in subst' new_var to_replace e e

let cse (e : expr) : expr option =
  let to_replace = equiv_sub e in
  if to_replace = [] then None else
  let rec cse' e to_replace =
    match to_replace with
    | [] -> Some e
    | x :: tl -> 
      let new_id = "#" ^ string_of_int(List.length to_replace) in
      let replace_x = Let(new_id, x ,subst (Var new_id) x e) in
      cse' replace_x tl 
    in cse' e to_replace 

(*let y = 3 in y * 10 + y * 10*)
let test = Binop(Add,
 Var "x",
  Let("x",Int 5,
   Binop(Add,
    Binop(Mult,Var "x",Int 10) , 
     Binop(Mult,Var "x",Int 10)
    )
   )
)

let test1 = 
  Binop(
  Add,
  Binop(
    Add,
    Binop(Add, Int(1), Var("x")),
    Binop(Add, Int(1), Var("x"))
  ),
  Let(
    "x",
    Int(1),
    Binop(Add, Int(1), Var("x"))
  )
)
