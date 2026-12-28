let concat_map f xs = List.concat ( List.map f xs )
;;
  
let rec choose m n =
  if m > n then [] else m::choose (m+1) n 
;;

let rec build_row ps n =
  match ps with
  | [] -> [List.init n (fun _ -> false)]
  | x::xs' ->
    concat_map (fun a ->
      let prefix = List.init (a - 1) (fun _ -> false) 
      and block = List.init x (fun _ -> true) in
      let gap = if n - x - (a - 1) > 0 then [false] else [] in
      let rest = build_row xs' (n - x - (a - 1) - List.length gap) in
      List.map (fun suffix -> prefix @ block @ gap @ suffix) rest
    ) (choose 1 (n - x + 1))
;;

let build_candidate pss n =
  let rec pom spec =
    match spec with
    | [] -> [[]]  
    | x::spec' ->
      let current_row_candidates = build_row x n in 
      let rest_candidates = pom spec' in  
      List.concat (List.map (fun curr_row_candidate ->
        List.map (fun rest_candidate -> curr_row_candidate :: rest_candidate) rest_candidates) current_row_candidates)
  in pom pss
;;

let rec verify_row ps xs =
  match ps with
  | [] -> List.for_all (fun x->x=false) xs
  | x::spec' ->
    let rec block_x x1 row1 = if x1 = -1 then verify_row spec' row1 else 
      match row1 with 
      | [] -> x1=0  && spec'=[]
      | r::row' -> if (x1>0 && r=true)||(x1=0 && r=false) then block_x (x1-1) row' else block_x x1 row'
    in (block_x x xs) 
;;

let rec verify_rows pss xss =
  match pss with 
  | [] -> true
  | xs::spec' -> verify_row xs (List.hd xss) && verify_rows spec' (List.tl xss) 
;;
  let rec transpose xss =
    match xss with
    | [] -> []
    | [] :: _ -> []
    | _ ->
      let heads, tails = List.fold_right (fun lst (hs, ts) ->
        match lst with
        | [] -> (hs, ts) 
        | h :: t -> (h :: hs, t :: ts)
      ) xss ([], [])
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