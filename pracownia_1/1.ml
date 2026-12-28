(*
let rec comp_list xs ys =
  match xs with 
  | [] -> if ( ys = [] ) then print_string "tak sa rowne" else print_string "nie, sa roznej dlugosci"
  | hx::tx ->
  match ys with 
  | [] -> print_string "nie, sa roznej dlugosci"
  | hy::ty -> if(hy=hx) then comp_list tx ty else print_string "nie"
  ;;

let rec map f xs =
    match xs with
    | [] -> []
    | head::tail -> (f head)::(map f tail)
  ;;

let rec append xs ys =
    match xs with
    | [] -> ys
    | x::xs' -> x::(append xs' ys)
  ;;
  
let rec concat xs =
    match xs with
    | [] -> []
    | ys::xs' -> append ys (concat xs')
  ;;
*)
let concat_map f xs = List.concat ( List.map f xs )
;;
  
let rec choose m n =
  if m > n then [] else m::choose (m+1) n 
;;
(*
let two_num_product m n = 
  concat_map (fun a -> concat_map (fun b -> if a*b=m then [a,b] else [] ) (choose a n) ) (choose 1 n)
;;
*)
(*
let rec build_row xs l =
  match xs with
  | [] -> List.init l (fun _-> false)
  | x::xs' -> 
    concat_map (fun a-> List.init (a-1) (fun _-> false) 
    @ (List.init x (fun _-> true)) 
    @ (if l-x=0 then [] else [false]) 
    @ (build_row xs' (l-x-a+1)) ) 
    (choose 1 (l-x+1))
;;
*)
let rec build_row xs l =
  match xs with
  | [] -> [List.init l (fun _ -> false)]
  | x::xs' ->
    concat_map (fun a ->
      let prefix = List.init (a - 1) (fun _ -> false) 
      and block = List.init x (fun _ -> true) in
      let gap = if l - x - (a - 1) > 0 then [false] else [] in
      let rest = build_row xs' (l - x - (a - 1) - List.length gap) in
      List.map (fun suffix -> prefix @ block @ gap @ suffix) rest
    ) (choose 1 (l - x + 1))
;;
(*
let build_candidate spec length =
  let rec pom spec length =
    match spec with
    | [] -> if List.length spec>0 then [build_row ([]) length] else [[]]
    | x::spec' -> [build_row x length] @ [pom spec' length]

  in pom spec length 
;;
*)
let build_candidate spec length =
  let rec pom spec =
    match spec with
    | [] -> [[]]  
    | x::spec' ->
      let current_row_candidates = build_row x length in 
      let rest_candidates = pom spec' in  
      List.concat (List.map (fun curr_row_candidate ->
        List.map (fun rest_candidate -> curr_row_candidate :: rest_candidate) rest_candidates) current_row_candidates)
  in pom spec
;;

let rec verify_row spec row =
  match spec with
  | [] -> List.for_all (fun x->x=false) row
  | x::spec' ->
    let rec block_x x1 row1 = if x1 = -1 then verify_row spec' row1 else 
      match row1 with 
      | [] -> x1=0  && spec'=[]
      | r::row' -> if (x1>0 && r=true)||(x1=0 && r=false) then block_x (x1-1) row' else block_x x1 row'
    in (block_x x row) 
;;

let rec verify_rows spec plansza =
  match spec with 
  | [] -> true
  | xs::spec' -> verify_row xs (List.hd plansza) && verify_rows spec' (List.tl plansza) 
;;
(*
let rec transpose lista_lista(*'a list list*) =
  match lista_lista with 
  | [] -> []
  | lista::lista_lista' ->
    List.map (fun x->[x]) lista 
;;

let rec transpose lista_lista(*'a list list*) =
  let rec first xs (*nty element xs*) = 
    match xs with
    | [] -> []
    | x::_ -> x in
    let pom xs_xs = Lista.map ( fun) xs_xs 
  ;;
*)
  let rec transpose list =
    match list with
    | [] -> []
    | [] :: _ -> []
    | _ ->
      let heads, tails = List.fold_right (fun lst (hs, ts) ->
        match lst with
        | [] -> (hs, ts) 
        | h :: t -> (h :: hs, t :: ts)
      ) list ([], [])
      in
      heads :: transpose tails
    ;;  

type nonogram_spec = {rows: int list list; cols: int list list} ;;

let solve_nonogram nono =
  build_candidate (nono.rows) (List.length (nono.cols))
  |> List.filter (fun xss -> transpose xss |> verify_rows nono.cols)
;;
let example_1 = {
  rows = [[2];[1];[1]];
  cols = [[1;1];[2]]
}
;;
let example_2 = {
  rows = [[2];[2;1];[1;1];[2]];
  cols = [[2];[2;1];[1;1];[2]]
}
;;
let big_example = {
  rows = [[1;2];[2];[1];[1];[2];[2;4];[2;6];[8];[1;1];[2;2]];
  cols = [[2];[3];[1];[2;1];[5];[4];[1;4;1];[1;5];[2;2];[2;1]]
}
;;